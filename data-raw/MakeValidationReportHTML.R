# Generate standalone, reviewer-friendly interactive HTML validation reports:
#   - INTL_Input_Validation_Review.html
#   - AUS_Input_Validation_Review.html
# Design principles:
#   - Single current Auto Verdict (Tables A-D rules; toggleable Table D Note 1)
#   - Author / Year leads every table, with Study ID beside it for reference
#   - Comparison-level Master vs. Extended checks separated from paper-level index checks
#   - One row per study/comparison in Priority Issues (no concatenated study IDs)
#   - Parser warnings (Range_In_CI, Prob_Missed) and clickable Tab 1 triage cards
# Uses ready4fun verb prefixes: assert_, get_, transform_, calculate_, add_, make_, knit_, write_, print_
# Writes ZERO files into the local compendium repo.

# ---- Assert ----

#' Assert required packages and Pandoc availability for standalone HTML rendering
#' @return Invisibly returns `TRUE`.
assert_html_review_deps <- function() {
  req_pkgs_chr <- c("rmarkdown", "knitr", "htmltools", "DT", "dplyr", "tidyr", "stringr")
  miss_chr <- req_pkgs_chr[!vapply(req_pkgs_chr, requireNamespace, logical(1L), quietly = TRUE)]
  if (length(miss_chr) > 0L) {
    stop(
      "Install missing package(s) first: install.packages(c(",
      paste(sprintf('"%s"', miss_chr), collapse = ", "), "))",
      call. = FALSE
    )
  }
  if (!rmarkdown::pandoc_available()) {
    stop("Pandoc is required to build self-contained HTML reports (usually bundled with RStudio).", call. = FALSE)
  }
  invisible(TRUE)
}

#' Assert output directory sits strictly outside the local compendium repo
#' @param out_dir_1L_chr Target output directory path.
#' @return Invisibly returns normalised output directory path.
assert_external_output_dir <- function(out_dir_1L_chr) {
  repo_dir_1L <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  out_abs_1L  <- normalizePath(out_dir_1L_chr, winslash = "/", mustWork = FALSE)
  if (startsWith(tolower(out_abs_1L), tolower(repo_dir_1L))) {
    stop(
      sprintf("Refusing to write inside local repo (%s). Set out_dir_1L_chr to your Shared Drive folder.", repo_dir_1L),
      call. = FALSE
    )
  }
  dir.create(out_dir_1L_chr, recursive = TRUE, showWarnings = FALSE)
  invisible(out_abs_1L)
}

# ---- Get ----

#' Get a character column safely from a tibble, returning fallback if absent
#' @param tb Tibble or data frame.
#' @param col_1L_chr Column name.
#' @param default_1L_chr Fallback scalar when column is absent.
#' @return Character vector of length `nrow(tb)`.
get_safe_col_chr <- function(tb, col_1L_chr, default_1L_chr = NA_character_) {
  if (col_1L_chr %in% names(tb)) as.character(tb[[col_1L_chr]]) else rep(default_1L_chr, nrow(tb))
}

#' Get a numeric column safely from a tibble, returning NA if absent
#' @param tb Tibble or data frame.
#' @param col_1L_chr Column name.
#' @return Numeric vector of length `nrow(tb)`.
get_safe_col_num <- function(tb, col_1L_chr) {
  if (col_1L_chr %in% names(tb)) suppressWarnings(as.numeric(tb[[col_1L_chr]])) else rep(NA_real_, nrow(tb))
}

#' Get first non-missing, non-blank element of a character vector
#' @param x Character vector.
#' @param fallback_1L_chr Scalar returned if no valid element exists.
#' @return Scalar character.
get_first_nonblank_chr <- function(x, fallback_1L_chr = NA_character_) {
  vals <- as.character(x)
  vals <- vals[!is.na(vals) & nzchar(trimws(vals)) & vals != "—"]
  if (length(vals) > 0L) vals[1L] else fallback_1L_chr
}

#' Get original Raw_Sum_CE_2024 extracts and Author_Year from visual_compare_tb
#' @param cohort_ls Locked cohort results list.
#' @return Tibble keyed by character `(Paper_id, .summary_row_id)`.
get_source_context_tb <- function(cohort_ls) {
  vc_tb <- cohort_ls[["pipe_ls"]][["visual_compare_tb"]]
  if (is.null(vc_tb) || !is.data.frame(vc_tb) || nrow(vc_tb) == 0L) {
    return(dplyr::tibble(
      Paper_id        = character(0),
      .summary_row_id = character(0),
      Source_Extract  = character(0),
      Author_Year_Src = character(0)
    ))
  }
  has_raw <- "Raw_Sum_CE_2024" %in% names(vc_tb)
  has_ay  <- "Author_Year" %in% names(vc_tb)
  if (!has_raw && !has_ay) {
    return(dplyr::tibble(
      Paper_id        = character(0),
      .summary_row_id = character(0),
      Source_Extract  = character(0),
      Author_Year_Src = character(0)
    ))
  }
  dplyr::tibble(
    Paper_id        = as.character(vc_tb[["Paper_id"]]),
    .summary_row_id = as.character(vc_tb[[".summary_row_id"]]),
    Source_Extract  = if (has_raw) transform_extract_text_chr(vc_tb[["Raw_Sum_CE_2024"]]) else NA_character_,
    Author_Year_Src = if (has_ay)  transform_clean_text_chr(vc_tb[["Author_Year"]])       else NA_character_
  ) |>
    dplyr::group_by(.data$Paper_id, .data$.summary_row_id) |>
    dplyr::summarise(
      Source_Extract  = get_first_nonblank_chr(.data$Source_Extract, NA_character_),
      Author_Year_Src = get_first_nonblank_chr(.data$Author_Year_Src, NA_character_),
      .groups = "drop"
    )
}

#' Get canonical one-row-per-study Author / Year lookup (preserving meta vs source strings)
#' @param cl_tb Cohort `classified_tb`.
#' @param src_ctx_tb Tibble from `get_source_context_tb()`.
#' @return Tibble with `Study_ID`, `Author_Year`, `Author_Year_Meta`, `Author_Year_Src`.
get_study_author_year_tb <- function(cl_tb, src_ctx_tb) {
  ids_chr <- sort(unique(as.character(cl_tb[["Paper_id"]])))
  meta_tb <- dplyr::tibble(
    Study_ID         = as.character(cl_tb[["Paper_id"]]),
    Author_Year_Meta = transform_clean_text_chr(get_safe_col_chr(cl_tb, "Author_Year"))
  ) |>
    dplyr::group_by(.data$Study_ID) |>
    dplyr::summarise(Author_Year_Meta = get_first_nonblank_chr(.data$Author_Year_Meta, NA_character_), .groups = "drop")

  src_tb <- if (nrow(src_ctx_tb) > 0L) {
    src_ctx_tb |>
      dplyr::group_by(.data$Paper_id) |>
      dplyr::summarise(Author_Year_Src = get_first_nonblank_chr(.data$Author_Year_Src, NA_character_), .groups = "drop") |>
      dplyr::rename(Study_ID = "Paper_id")
  } else {
    dplyr::tibble(Study_ID = character(0), Author_Year_Src = character(0))
  }

  dplyr::tibble(Study_ID = ids_chr) |>
    dplyr::left_join(meta_tb, by = "Study_ID") |>
    dplyr::left_join(src_tb,  by = "Study_ID") |>
    dplyr::mutate(
      Author_Year = dplyr::coalesce(.data$Author_Year_Meta, .data$Author_Year_Src, paste0("Study ", .data$Study_ID))
    )
}

# ---- Transform ----

#' Transform messy line breaks and excess whitespace into readable single-line text
#' @param x Character vector.
#' @return Cleaned character vector.
transform_clean_text_chr <- function(x) {
  z <- gsub("[\\r\\n]+", " | ", as.character(x), perl = TRUE)
  z <- stringr::str_squish(z)
  z[!nzchar(z)] <- NA_character_
  z
}

#' Transform multi-block Raw_Sum_CE_2024 extracts into scannable plain text with block breaks
#' @param x Character vector of raw summary cell extracts.
#' @return Plain UTF-8 text preserving newlines between `---` blocks (Excel/CSV friendly).
transform_extract_text_chr <- function(x) {
  z <- as.character(x)
  z <- gsub("\\r\\n|\\r", "\n", z)
  z <- gsub("\\n*\\s*-{3,}\\s*\\n*", "\n\n────────────\n\n", z, perl = TRUE)
  z <- gsub("[ \\t]+", " ", z)
  z <- gsub(" ?\\n ?", "\n", z)
  z <- trimws(z)
  z[!nzchar(z)] <- NA_character_
  z
}

#' Transform time-horizon text into a normalised comparison key
#' @param x Character vector of time horizons.
#' @return Normalised key vector.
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

#' Transform internal EE_Type_Detail codes into plain reviewer labels
#' @param x Character vector of `EE_Type_Detail` values.
#' @return Plain-English label vector.
transform_ee_label_chr <- function(x) {
  dplyr::case_when(
    x == "CUA"          ~ "CUA (QALY/DALY)",
    x == "CEA"          ~ "CEA (Natural Unit)",
    x == "NB"           ~ "Net Benefit (INMB/NMB)",
    x == "CBA_Ratio"    ~ "ROI / BCR Ratio",
    x == "ICER_Unk"     ~ "ICER (Unit Missing)",
    x == "Not_Reported" ~ "Not Reported Text",
    is.na(x)            ~ "Not Classified",
    TRUE                ~ as.character(x)
  )
}

#' Transform CE verdict codes into consistent plain labels
#' @param x Character vector of CE verdicts.
#' @param short_lgl Logical; shorten Table A ROI judgement wording for compact displays.
#' @return Plain-English verdict vector.
transform_verdict_label_chr <- function(x, short_lgl = FALSE) {
  z <- stringr::str_squish(as.character(x))
  dplyr::case_when(
    is.na(z) | !nzchar(z) ~ "Unscored / NA",
    short_lgl & grepl("check with cm", z, ignore.case = TRUE)    ~ "ROI > 1 (Check CM)",
    short_lgl & grepl("check with cathy", z, ignore.case = TRUE) ~ "Check w/ Cathy",
    TRUE ~ z
  )
}

#' Transform a tibble by attaching compact duplicate-safe row keys
#' @param tb Classified cohort tibble.
#' @return Tibble with `.k` and `.kd` columns.
transform_row_key_tb <- function(tb) {
  tb |>
    dplyr::mutate(
      .k = paste(
        dplyr::coalesce(as.character(.data$Paper_id), "<NA>"),
        dplyr::coalesce(as.character(.data$.summary_row_id), "<NA>"),
        dplyr::coalesce(stringr::str_squish(as.character(.data$Perspective)), "<NA>"),
        dplyr::coalesce(stringr::str_squish(as.character(.data$Final_Result_Text)), "<NA>"),
        sep = "||"
      )
    ) |>
    dplyr::group_by(.data$.k) |>
    dplyr::mutate(.kd = dplyr::row_number()) |>
    dplyr::ungroup()
}

#' Transform a numeric vector to rounded character or dash when missing
#' @param x Numeric vector.
#' @param digits_1L_int Decimal places.
#' @return Character vector.
transform_fmt_num_chr <- function(x, digits_1L_int = 3L) {
  ifelse(is.na(x), "—", formatC(x, format = "f", digits = digits_1L_int))
}

#' Transform monetary/numeric values to clean comma-formatted display text
#' @param x Numeric vector.
#' @return Character vector.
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

# ---- Add ----

#' Add Tables A-D CE assessment and 3-tier bounded QA columns
#' @param tb Cohort tibble containing result text, parsed numeric, CI, and probability fields.
#' @param is_intl_1L Logical; `TRUE` for International cohort, `FALSE` for Australia.
#' @param intl_gt_high_not_ce_1L_lgl Logical; when `TRUE` (default), enforces Table D Note 1
#'   (International point estimates above A$96,000 scored `Not CE` regardless of CI/probability).
#'   Set `FALSE` to apply Table A probability and lower-bound CI branches in sensitivity checks.
#' @param t_low_1L Lower WTP threshold in AUD (default `64000`).
#' @param t_high_1L Upper WTP threshold in AUD (default `96000`).
#' @param prob_cut_1L Minimum probability threshold for CE (default `0.60`).
#' @return `tb` with `CE_Algo_Fixed`, `CE_QA_Detail`, `CE_Match_Tier`, `Range_In_CI_lgl`, and `Prob_Missed_lgl`.
add_official_ce_qa_tb <- function(tb,
                                  is_intl_1L                 = TRUE,
                                  intl_gt_high_not_ce_1L_lgl = TRUE,
                                  t_low_1L                   = 64000,
                                  t_high_1L                  = 96000,
                                  prob_cut_1L                = 0.60) {
  txt_raw  <- dplyr::coalesce(get_safe_col_chr(tb, "Final_Result_Text"), "")
  txt_low  <- tolower(txt_raw)
  stat_u   <- toupper(trimws(dplyr::coalesce(get_safe_col_chr(tb, "Statistic_Type"), "")))
  out_u    <- toupper(trimws(dplyr::coalesce(get_safe_col_chr(tb, "Outcome_Measure"), "")))
  ce_stat  <- tolower(trimws(dplyr::coalesce(get_safe_col_chr(tb, "Cost_Effectiveness_Status"), "")))
  ce_val   <- get_safe_col_num(tb, "Cost_Effectiveness_Value")
  ce_lo    <- get_safe_col_num(tb, "CE_CI_Lower")
  ce_hi    <- get_safe_col_num(tb, "CE_CI_Upper")
  prob_raw <- get_safe_col_num(tb, "CE_Probability")
  prob_ce  <- dplyr::if_else(!is.na(prob_raw) & prob_raw > 1, prob_raw / 100, prob_raw)
  prob_wtp <- get_safe_col_num(tb, "CE_Prob_WTP")
  sw_col   <- if ("SW_Quadrant" %in% names(tb)) dplyr::coalesce(as.logical(tb[["SW_Quadrant"]]), FALSE) else rep(FALSE, nrow(tb))
  rev_v    <- trimws(get_safe_col_chr(tb, "CE_Code_Reviewer"))

  has_ci   <- !is.na(ce_lo) & !is.na(ce_hi)
  has_prob <- !is.na(prob_ce)

  # CEAC monotonicity guards (matches compendium::make_sec_a_ce_chr)
  p_low_ge  <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_low_1L)
  p_low_lt  <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_low_1L)
  p_mid_ge  <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_high_1L)
  p_mid_lt  <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_high_1L)
  p_high_ge <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_high_1L)
  p_high_lt <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_high_1L)

  # Table C routing & SW QALY-loss guards
  is_sw <- sw_col | grepl("saving\\s+per\\s+(qaly|daly)\\s+loss|per\\s+(qaly|daly)\\s+loss|south[- ]?west|less\\s+costly.*less\\s+effective", txt_low)
  is_nat_text <- grepl(
    "point\\s+improved|per\\s+case|responder|perceived\\s+recovery|day\\s+worked|\\bcwly\\b|symptom|remission|episode|avoided|prevented|hospital[- ]?free|relapse|abstinen",
    txt_low
  )
  is_util_col <- out_u %in% c("QALY", "QALYS", "DALY", "DALYS", "HALY", "HALYS", "HLY", "HLYS", "QALE")
  is_util_txt <- grepl("\\bqalys?\\b|\\bdalys?\\b", txt_low) & !is_nat_text
  is_util     <- is_util_col | is_util_txt

  is_not_rep <- grepl("not\\s+reported", txt_low) & is.na(ce_val)
  is_nb      <- stat_u %in% c("INMB", "NMB") | grepl("\\binmb\\b|\\bnmb\\b|net\\s+(monetary\\s+)?benefit", txt_low)
  is_ratio   <- stat_u %in% c("ROI", "BCR")  | grepl("\\broi\\b|\\bbcr\\b|return\\s+on\\s+investment|benefit[- ]?cost\\s+ratio", txt_low)
  roi_val    <- dplyr::if_else(is_ratio & grepl("%", txt_raw) & !is.na(ce_val) & ce_val > 10, ce_val / 100, ce_val)

  is_dom_pos <- (ce_stat == "dominant" | (grepl("\\bdominant\\b|cost[- ]?saving", txt_low) &
                                            !grepl("not\\s+cost[- ]?saving|\\bdominated\\b|saving\\s+per\\s+(qaly|daly)\\s+loss", txt_low))) & !is_sw
  is_dom_neg <- (ce_stat == "dominated" | grepl("\\bdominated\\b", txt_low)) & !is_sw

  # Parser audit flags
  range_in_ci_lgl <- has_ci & grepl("\\bto\\b|\\u2013|\\u2014", txt_low) & !grepl("95%|\\bci\\b|\\bcri?\\b|cred|confidence|uncertainty", txt_low)
  prob_missed_lgl <- !has_prob & grepl("probab|chance", txt_low)

  # Official verdict (Tables A & C + toggleable Table D Note 1)
  off_chr <- dplyr::case_when(
    is_not_rep ~ NA_character_,
    # Table A: iNMB / NMB
    is_nb & !is.na(ce_val) & ce_val > 0 & has_ci & ce_lo > 0 ~ "CE",
    is_nb & !is.na(ce_val) & ce_val < 0 & has_ci & ce_hi < 0 ~ "Not CE",
    is_nb & !is.na(ce_val) & has_ci & ce_lo <= 0 & ce_hi >= 0 ~ "Uncertain",
    is_nb & !is.na(ce_val) & !has_ci & !has_prob ~ "Uncertain",
    is_nb ~ "Uncertain",
    # Table A: ROI / BCR
    is_ratio & !is.na(roi_val) & roi_val > 1 & !has_ci & !has_prob ~ "Read paper and make judgement call, check with CM if still unsure",
    is_ratio & !is.na(roi_val) & roi_val < 1 & !has_ci & !has_prob ~ "Not CE",
    is_ratio ~ "Uncertain",
    # Table C: Natural-unit CEA & unlabelled non-utility ICERs
    !is_util & is_dom_pos ~ "CE",
    !is_util & is_dom_neg ~ "Not CE",
    !is_util ~ "Uncertain",
    # Table A: Utility (QALY/DALY) ICERs
    is_dom_neg ~ "Not CE",
    is_sw & !is.na(ce_val) & abs(ce_val) > t_low_1L ~ "CE",
    is_sw & !is.na(ce_val) & abs(ce_val) < t_low_1L ~ "Not CE",
    is_sw & !is.na(ce_val) & abs(ce_val) == t_low_1L ~ "Uncertain",
    !is_dom_pos & !is.na(ce_val) & ce_val < 0 ~ "Uncertain",
    is_dom_pos | (!is.na(ce_val) & ce_val < t_low_1L) ~ dplyr::case_when(
      p_low_ge ~ "CE",
      p_low_lt ~ "Uncertain",
      has_ci & ce_hi < t_low_1L ~ "CE",
      has_ci & ce_hi >= t_low_1L & ce_hi <= t_high_1L ~ "Marginally CE",
      has_ci & ce_hi > t_high_1L ~ "Uncertain",
      TRUE ~ "Uncertain"
    ),
    !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L ~ dplyr::case_when(
      p_mid_ge ~ "Marginally CE",
      p_mid_lt ~ "Uncertain",
      has_ci & ce_hi <= t_high_1L ~ "Marginally CE",
      has_ci & ce_hi > t_high_1L ~ "Uncertain",
      TRUE ~ "Uncertain"
    ),
    !is.na(ce_val) & ce_val > t_high_1L ~ dplyr::case_when(
      is_intl_1L & intl_gt_high_not_ce_1L_lgl ~ "Not CE",
      p_high_lt ~ "Not CE",
      p_high_ge ~ "Uncertain",
      has_ci & ce_lo > t_high_1L ~ "Not CE",
      !has_ci & !p_high_ge & !p_high_lt ~ "Not CE",
      TRUE ~ "Uncertain"
    ),
    TRUE ~ NA_character_
  )

  # Bounded QA enrichment (widens ONLY Table A "no uncertainty reported" Uncertain rows)
  qa_detail_chr <- dplyr::case_when(
    is_not_rep ~ "Unscored [Not reported]",
    is_nb & !is.na(ce_val) & ce_val > 0 & !has_ci & !has_prob ~ "Uncertain [CE or Uncertain if CI checked]",
    is_nb & !is.na(ce_val) & ce_val < 0 & !has_ci & !has_prob ~ "Uncertain [Not CE or Uncertain if CI checked]",
    is_nb & off_chr == "Uncertain" ~ "Uncertain [iNMB CI crosses $0 / edge case]",
    is_ratio & off_chr == "Read paper and make judgement call, check with CM if still unsure" ~ "Manual judgement requested (ROI > 1, no CI)",
    is_ratio & off_chr == "Uncertain" ~ "Uncertain [ROI edge case — check source]",
    !is_util & is_nat_text & off_chr == "Uncertain" ~ "Uncertain [Table C: natural unit — check paper]",
    !is_util & !is_nat_text & off_chr == "Uncertain" ~ "Uncertain [Missing outcome unit — confirm Table A vs C]",
    is_util & !is_dom_pos & !is_dom_neg & !is_sw & !is.na(ce_val) & ce_val < 0 ~ "Uncertain [Negative ICER — check quadrant]",
    is_util & (is_dom_pos | (!is.na(ce_val) & ce_val < t_low_1L)) & !has_ci & !has_prob ~ "Uncertain [CE or Uncertain if CI/prob checked]",
    is_util & !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L & !has_ci & !has_prob ~ "Uncertain [Marginally CE or Uncertain if CI/prob checked]",
    is_util & off_chr == "Uncertain" & (has_ci | has_prob) ~ "Uncertain [Uncertainty reported — inconclusive / mixed CI]",
    TRUE ~ dplyr::coalesce(off_chr, "Unscored [Missing numeric info]")
  )

  allow_chr <- dplyr::case_when(
    grepl("\\[CE or Uncertain if", qa_detail_chr) ~ "CE; Uncertain",
    grepl("\\[Marginally CE or Uncertain if", qa_detail_chr) ~ "Marginally CE; Uncertain",
    grepl("\\[Not CE or Uncertain if", qa_detail_chr) ~ "Not CE; Uncertain",
    TRUE ~ NA_character_
  )

  in_allow <- mapply(function(r, a) {
    if (is.na(r) || is.na(a)) return(FALSE)
    r %in% trimws(strsplit(a, ";", fixed = TRUE)[[1L]])
  }, rev_v, allow_chr, USE.NAMES = FALSE)

  tier_chr <- dplyr::case_when(
    is.na(rev_v) | !nzchar(rev_v) | is_not_rep | is.na(off_chr) ~ "Unscored (NA / Not reported)",
    grepl("Manual judgement", qa_detail_chr) ~ "Manual judgement requested (Table A ROI > 1)",
    grepl("Table C: natural unit", qa_detail_chr) ~ "Table C: natural unit (reviewer judgement)",
    grepl("Missing outcome unit", qa_detail_chr) ~ "Missing outcome unit (check source)",
    grepl("Negative ICER", qa_detail_chr) ~ "Negative ICER (check quadrant)",
    rev_v == off_chr ~ "Exact Match (Tables A-D)",
    in_allow ~ "Within no-CI band (verify paper)",
    TRUE ~ "Disagreement (check source)"
  )

  dplyr::mutate(
    tb,
    CE_Algo_Fixed   = off_chr,
    CE_QA_Detail    = qa_detail_chr,
    CE_Match_Tier   = tier_chr,
    Range_In_CI_lgl = range_in_ci_lgl,
    Prob_Missed_lgl = prob_missed_lgl
  )
}

# ---- Make: Currency Index & Comparison-Level Cross-Checks ----

#' Make separated comparison-level cross-check and paper-level index audit bundle
#' @param cohort_ls Locked cohort results list.
#' @param author_year_tb One-row-per-study Author / Year lookup from `get_study_author_year_tb()`.
#' @return Named list with `row_checks_tb` (keyed by `.k`, `.kd`), `comp_display_tb`,
#'   `papers_display_tb`, `harm_summary_tb`, and summary counts.
make_currency_conv_ls <- function(cohort_ls, author_year_tb) {
  cl_tb  <- cohort_ls[["classified_tb"]]
  p3_raw <- cohort_ls[["pipe_ls"]][["stage3_ls"]][["paper_conversion_tb"]]
  p4_raw <- cohort_ls[["pipe_ls"]][["stage4_ls"]][["conversion_factors_tb"]]
  aud_tb <- cohort_ls[["pipe_ls"]][["stage4_ls"]][["conversion_audit_tb"]]

  study_ids_chr <- sort(unique(as.character(cl_tb[["Paper_id"]])))
  n_rows_by_id  <- cl_tb |>
    dplyr::transmute(Study_ID = as.character(.data$Paper_id)) |>
    dplyr::count(.data$Study_ID, name = "Comparisons")

  # Paper-level Stage 3 + Stage 4 index tables (strictly 1 row per Study_ID)
  base_p_tb <- dplyr::tibble(Study_ID = study_ids_chr) |>
    dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID")

  if (!is.null(p3_raw) && is.data.frame(p3_raw) && nrow(p3_raw) > 0L) {
    p3_ded <- p3_raw |>
      dplyr::mutate(Study_ID = as.character(.data$Paper_id)) |>
      dplyr::distinct(.data$Study_ID, .keep_all = TRUE)
    p3_clean <- dplyr::tibble(
      Study_ID             = p3_ded[["Study_ID"]],
      Country              = dplyr::coalesce(get_safe_col_chr(p3_ded, "Country"), "—"),
      Source_Currency      = dplyr::coalesce(get_safe_col_chr(p3_ded, "Source_Currency"), "—"),
      Source_Price_Year    = dplyr::coalesce(get_safe_col_chr(p3_ded, "Source_Price_Year"), "—"),
      Target_Curr_Yr       = paste0(
        dplyr::coalesce(get_safe_col_chr(p3_ded, "Target_Currency"), "AUD"), " ",
        dplyr::coalesce(get_safe_col_chr(p3_ded, "Target_Price_Year"), "2024")
      ),
      Health_Index_Status  = dplyr::coalesce(get_safe_col_chr(p3_ded, "Health_Index_Status"), "—"),
      Health_Fallback_lgl  = dplyr::coalesce(as.logical(p3_ded[["Health_Index_Fallback_Lgl"]]), FALSE),
      General_Index_Status = dplyr::coalesce(get_safe_col_chr(p3_ded, "General_Index_Status"), "—"),
      Health_Factor_S3     = get_safe_col_num(p3_ded, "Health_Combined_Factor"),
      General_Factor_S3    = get_safe_col_num(p3_ded, "General_Combined_Factor")
    )
    base_p_tb <- dplyr::left_join(base_p_tb, p3_clean, by = "Study_ID")
  } else {
    base_p_tb <- base_p_tb |>
      dplyr::mutate(
        Country = "—", Source_Currency = "—", Source_Price_Year = "—", Target_Curr_Yr = "AUD 2024",
        Health_Index_Status = "—", Health_Fallback_lgl = FALSE, General_Index_Status = "—",
        Health_Factor_S3 = NA_real_, General_Factor_S3 = NA_real_
      )
  }

  if (!is.null(p4_raw) && is.data.frame(p4_raw) && nrow(p4_raw) > 0L) {
    p4_ded <- p4_raw |>
      dplyr::mutate(Study_ID = as.character(.data$Paper_id)) |>
      dplyr::distinct(.data$Study_ID, .keep_all = TRUE)
    p4_clean <- dplyr::tibble(
      Study_ID           = p4_ded[["Study_ID"]],
      Conv_Factor_Source = dplyr::coalesce(get_safe_col_chr(p4_ded, "Conversion_Factor_Source"), "—"),
      Off_Health_Factor  = get_safe_col_num(p4_ded, "Off_Health_Factor"),
      Emp_Factor         = get_safe_col_num(p4_ded, "Emp_Factor"),
      Emp_Rel_Spread     = get_safe_col_num(p4_ded, "Emp_Rel_Spread"),
      Emp_Safe_raw       = as.logical(p4_ded[["Emp_Factor_Safe"]]),
      N_Emp_Pairs        = suppressWarnings(as.integer(p4_ded[["N_Emp_Pairs"]]))
    )
    base_p_tb <- dplyr::left_join(base_p_tb, p4_clean, by = "Study_ID")
  } else {
    base_p_tb <- base_p_tb |>
      dplyr::mutate(
        Conv_Factor_Source = "—", Off_Health_Factor = NA_real_, Emp_Factor = NA_real_,
        Emp_Rel_Spread = NA_real_, Emp_Safe_raw = NA, N_Emp_Pairs = NA_integer_
      )
  }

  # Paper-level pending PPP/CPI flag from classified_tb
  pending_by_id <- cl_tb |>
    dplyr::transmute(
      Study_ID = as.character(.data$Paper_id),
      conv_src = dplyr::coalesce(get_safe_col_chr(cl_tb, "Conversion_Factor_Source"), "")
    ) |>
    dplyr::group_by(.data$Study_ID) |>
    dplyr::summarise(has_pending_row_lgl = any(.data$conv_src == "Pending_Official_PPP_CPI"), .groups = "drop")

  # Match comparison-level conversion_audit_tb rows to exact classified_tb rows via implied ratio
  cl_k <- transform_row_key_tb(cl_tb) |>
    dplyr::mutate(
      .row_idx   = dplyr::row_number(),
      .pid       = as.character(.data$Paper_id),
      .persp_k   = tolower(stringr::str_squish(dplyr::coalesce(as.character(.data$Perspective), "<NA>"))),
      .hor_k     = transform_horizon_safe_chr(get_safe_col_chr(cl_tb, "Time_Horizon")),
      .out_k     = tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(cl_tb, "Outcome_Measure"), "<NA>"))),
      .m_ce      = get_safe_col_num(cl_tb, "Master_Orig_CE"),
      .m_cost    = get_safe_col_num(cl_tb, "Master_Orig_Cost"),
      .i_cost    = get_safe_col_num(cl_tb, "Incremental_Cost"),
      .i_out     = get_safe_col_num(cl_tb, "Incremental_Outcome"),
      .harm_txt  = dplyr::coalesce(get_safe_col_chr(cl_tb, "Harmonisation_Flag"), ""),
      .sr_chr    = get_safe_col_chr(cl_tb, ".summary_row_id"),
      .ro_chr    = get_safe_col_chr(cl_tb, ".src_row_ord"),
      .ref_code  = ifelse(!is.na(.data$.ro_chr), paste0("S", .data$.sr_chr, " / #", .data$.ro_chr), paste0("S", .data$.sr_chr))
    ) |>
    dplyr::left_join(
      dplyr::select(
        base_p_tb,
        "Study_ID",
        Author_Year_P3       = "Author_Year",
        "Health_Factor_S3",
        Source_Currency_P3   = "Source_Currency",
        Source_Price_Year_P3 = "Source_Price_Year"
      ),
      by = c(".pid" = "Study_ID")
    )

  has_aud_rows <- !is.null(aud_tb) && is.data.frame(aud_tb) && nrow(aud_tb) > 0L
  matched_aud_list   <- list()
  unmatched_aud_list <- list()

  if (has_aud_rows) {
    for (ai in seq_len(nrow(aud_tb))) {
      ar      <- aud_tb[ai, , drop = FALSE]
      a_pid   <- as.character(ar[["Paper_id"]][1L])
      a_persp <- tolower(stringr::str_squish(dplyr::coalesce(as.character(ar[["Perspective"]][1L]), "<NA>")))
      a_hor   <- transform_horizon_safe_chr(get_safe_col_chr(ar, "Time_Horizon")[1L])
      a_out   <- tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(ar, "Outcome_Measure")[1L], "<NA>")))
      a_imp   <- suppressWarnings(as.numeric(ar[["Reviewer_Implied_Factor"]][1L]))
      a_off   <- suppressWarnings(as.numeric(ar[["Official_Track_Factor"]][1L]))
      a_alt   <- suppressWarnings(as.numeric(ar[["Official_Alt_Factor"]][1L]))
      a_diff  <- suppressWarnings(as.numeric(ar[["Min_Rel_Diff"]][1L]))
      a_stat  <- dplyr::coalesce(as.character(ar[["Audit_Status"]][1L]), "—")
      a_rsn   <- dplyr::coalesce(as.character(ar[["Audit_Reason"]][1L]), "—")
      a_met   <- tolower(dplyr::coalesce(get_safe_col_chr(ar, "Metric")[1L], ""))
      is_cost_met <- grepl("cost", a_met) && !grepl("icer|qaly|daly", a_met)

      cands <- cl_k |> dplyr::filter(.data$.pid == a_pid, .data$.persp_k == a_persp, .data$.out_k == a_out)
      if (nrow(cands) > 0L && any(cands$.hor_k == a_hor)) {
        cands <- dplyr::filter(cands, .data$.hor_k == a_hor)
      }

      chosen_idx <- NA_integer_
      match_via  <- "Unmatched (paper-level)"

      if (nrow(cands) > 0L && !is.na(a_imp)) {
        fac_vec   <- dplyr::coalesce(rep(a_off, nrow(cands)), cands$.row_idx * 0 + cands$Health_Factor_S3)
        calc_icer <- dplyr::if_else(
          !is.na(cands$.m_ce) & !is.na(cands$.i_cost) & !is.na(cands$.i_out) &
            cands$.i_cost != 0 & cands$.i_out != 0 & !is.na(fac_vec),
          (cands$.m_ce / (cands$.i_cost / cands$.i_out)) * fac_vec,
          NA_real_
        )
        calc_cost <- dplyr::if_else(
          !is.na(cands$.m_cost) & !is.na(cands$.i_cost) & cands$.i_cost != 0 & !is.na(fac_vec),
          (cands$.m_cost / cands$.i_cost) * fac_vec,
          NA_real_
        )
        calc_vec <- if (is_cost_met) dplyr::coalesce(calc_cost, calc_icer) else dplyr::coalesce(calc_icer, calc_cost)
        diffs    <- abs(calc_vec - a_imp)
        tol      <- max(0.01, 0.02 * abs(a_imp))
        ok_pos   <- which(!is.na(diffs) & diffs <= tol)
        if (length(ok_pos) > 0L) {
          best_p     <- ok_pos[which.min(diffs[ok_pos])]
          chosen_idx <- cands$.row_idx[best_p]
          match_via  <- "Exact ratio match"
        }
      }

      if (is.na(chosen_idx) && nrow(cands) == 1L) {
        chosen_idx <- cands$.row_idx[1L]
        match_via  <- "Unique key match"
      }

      status_lbl <- dplyr::case_when(
        a_stat == "Implausible_Conversion" ~ "High - Master/Ext. Mismatch",
        a_stat == "Minor_Source_Diff"      ~ "Medium - Source Diff",
        a_stat == "Aligned_With_Official"  ~ "OK - Aligned",
        TRUE                               ~ "Medium - Check Source"
      )
      plain_rsn <- if (a_stat == "Implausible_Conversion") {
        paste0("Master vs. Extended mismatch: ", a_rsn, " (check source values — currency index itself may be fine).")
      } else {
        a_rsn
      }

      rec <- dplyr::tibble(
        .row_idx        = chosen_idx,
        Study_ID        = a_pid,
        Aud_Status_Lbl  = status_lbl,
        Aud_Raw_Status  = a_stat,
        Aud_Perspective = dplyr::coalesce(as.character(ar[["Perspective"]][1L]), "Unspecified"),
        Aud_Horizon     = dplyr::coalesce(get_safe_col_chr(ar, "Time_Horizon")[1L], "Not stated"),
        Aud_Outcome     = dplyr::coalesce(get_safe_col_chr(ar, "Outcome_Measure")[1L], "Not stated"),
        Aud_Currency    = dplyr::coalesce(get_safe_col_chr(ar, "Source_Currency")[1L], "—"),
        Aud_Implied     = a_imp,
        Aud_Official    = a_off,
        Aud_Alt         = a_alt,
        Aud_Rel_Diff    = a_diff,
        Aud_Reason      = plain_rsn,
        Match_Via       = match_via
      )

      if (!is.na(chosen_idx)) {
        matched_aud_list[[length(matched_aud_list) + 1L]] <- rec
      } else {
        unmatched_aud_list[[length(unmatched_aud_list) + 1L]] <- rec
      }
    }
  }

  # Collapse matched audit rows to max 1 per .row_idx (keep highest severity if ever >1)
  sev_ord <- c("High - Master/Ext. Mismatch", "Medium - Source Diff", "Low - Approx Cost Index", "OK - Aligned", "OK - No Flags")
  matched_aud_tb <- if (length(matched_aud_list) > 0L) {
    dplyr::bind_rows(matched_aud_list) |>
      dplyr::mutate(.sev = match(.data$Aud_Status_Lbl, sev_ord)) |>
      dplyr::arrange(.data$.row_idx, .data$.sev) |>
      dplyr::group_by(.data$.row_idx) |>
      dplyr::summarise(
        Aud_Status_Lbl = dplyr::first(.data$Aud_Status_Lbl),
        Aud_Raw_Status = dplyr::first(.data$Aud_Raw_Status),
        Aud_Implied    = dplyr::first(.data$Aud_Implied),
        Aud_Official   = dplyr::first(.data$Aud_Official),
        Aud_Rel_Diff   = dplyr::first(.data$Aud_Rel_Diff),
        Aud_Reason     = paste(unique(.data$Aud_Reason), collapse = " | "),
        Match_Via      = dplyr::first(.data$Match_Via),
        .groups = "drop"
      )
  } else {
    dplyr::tibble(
      .row_idx = integer(0), Aud_Status_Lbl = character(0), Aud_Raw_Status = character(0),
      Aud_Implied = numeric(0), Aud_Official = numeric(0), Aud_Rel_Diff = numeric(0),
      Aud_Reason = character(0), Match_Via = character(0)
    )
  }

  # Row-level check table joined strictly 1:1 with cl_k
  row_joined_tb <- cl_k |>
    dplyr::left_join(matched_aud_tb, by = ".row_idx") |>
    dplyr::mutate(
      has_approx_row = grepl("APPROX|BLENDED|GENERAL_GDP_CPI", .data$.harm_txt),
      ext_imp_src_yr = dplyr::if_else(
        !is.na(.data$.i_cost) & !is.na(.data$.i_out) & .data$.i_out != 0 & !is.na(dplyr::coalesce(.data$Aud_Official, .data$Health_Factor_S3)),
        (.data$.i_cost / dplyr::coalesce(.data$Aud_Official, .data$Health_Factor_S3)) / .data$.i_out,
        NA_real_
      ),
      Row_Check_Status = dplyr::case_when(
        !is.na(.data$Aud_Status_Lbl) ~ .data$Aud_Status_Lbl,
        .data$has_approx_row         ~ "Low - Approx Cost Index",
        TRUE                         ~ "OK - No Flags"
      ),
      Row_Check_Note = dplyr::case_when(
        !is.na(.data$Aud_Reason) & .data$has_approx_row ~ paste0(.data$Aud_Reason, " | Approximate/blended/general cost index used."),
        !is.na(.data$Aud_Reason)                        ~ .data$Aud_Reason,
        .data$has_approx_row                            ~ "Approximate, blended, or general GDP/CPI factor applied to cost point or CI.",
        TRUE                                            ~ "No comparison-level conversion issue flagged."
      )
    )

  # Compact key table for joining onto base_tb
  row_checks_tb <- dplyr::transmute(
    row_joined_tb,
    .k, .kd,
    Row_Check_Status,
    Row_Check_Note,
    Row_Aud_Implied = .data$Aud_Implied,
    Row_Aud_Official = .data$Aud_Official,
    Row_Ext_Imp_Src = .data$ext_imp_src_yr,
    Row_Master_CE   = .data$.m_ce,
    Row_Inc_Cost    = .data$.i_cost,
    Row_Inc_Out     = .data$.i_out
  )

  # Count comparison-level mismatches per Study_ID (informational column on paper index table)
  mismatch_by_id <- row_joined_tb |>
    dplyr::group_by(.pid) |>
    dplyr::summarise(
      n_row_high = sum(.data$Row_Check_Status == "High - Master/Ext. Mismatch"),
      n_row_med  = sum(.data$Row_Check_Status == "Medium - Source Diff"),
      .groups = "drop"
    ) |>
    dplyr::rename(Study_ID = ".pid")

  # Unmatched audit rows (if any) stay visible in comp_display_tb
  unmatched_disp_tb <- if (length(unmatched_aud_list) > 0L) {
    dplyr::bind_rows(unmatched_aud_list) |>
      dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
      dplyr::transmute(
        `Check Status`         = .data$Aud_Status_Lbl,
        `Author / Year`        = .data$Author_Year,
        `Study ID`             = .data$Study_ID,
        `Row Ref`              = "Unmatched",
        `Intervention`         = "See study rows",
        `Perspective`          = .data$Aud_Perspective,
        `Time Horizon`         = .data$Aud_Horizon,
        `Outcome`              = .data$Aud_Outcome,
        `Currency / Yr`        = .data$Aud_Currency,
        `Master Value`         = "—",
        `Ext. Cost (2024 AUD)` = "—",
        `Ext. Outcome`         = "—",
        `Ext. Implied (Src)`   = "—",
        `Implied Ratio`        = transform_fmt_num_chr(.data$Aud_Implied, 3L),
        `Official Factor`      = transform_fmt_num_chr(.data$Aud_Official, 3L),
        `Rel. Diff`            = ifelse(is.na(.data$Aud_Rel_Diff), "—", sprintf("%.1f%%", 100 * .data$Aud_Rel_Diff)),
        `Match Method`         = .data$Match_Via,
        `Plain Explanation`    = .data$Aud_Reason,
        `Original Extract`     = "Paper-level unmatched audit record"
      )
  } else {
    dplyr::tibble()
  }

  # Build Tab 4 comparison-level display table (all audit rows + any approx-index rows)
  src_ext_df <- get_source_context_tb(cohort_ls)
  comp_sel <- row_joined_tb |>
    dplyr::filter(.data$Row_Check_Status != "OK - No Flags") |>
    dplyr::left_join(dplyr::select(src_ext_df, "Paper_id", ".summary_row_id", "Source_Extract"),
                     by = c(".pid" = "Paper_id", ".sr_chr" = ".summary_row_id"))

  comp_matched_tb <- if (nrow(comp_sel) > 0L) {
    dplyr::transmute(
      comp_sel,
      `Check Status`         = .data$Row_Check_Status,
      `Author / Year`        = .data$Author_Year_P3,
      `Study ID`             = .data$.pid,
      `Row Ref`              = .data$.ref_code,
      `Intervention`         = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(comp_sel, "Final_Intervention")), "Not stated"),
      `Perspective`          = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(comp_sel, "Perspective")), "Unspecified"),
      `Time Horizon`         = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(comp_sel, "Time_Horizon")), "Not stated"),
      `Outcome`              = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(comp_sel, "Outcome_Measure")), "Not stated"),
      `Currency / Yr`        = trimws(paste(dplyr::coalesce(.data$Source_Currency_P3, "—"), dplyr::coalesce(.data$Source_Price_Year_P3, ""))),
      `Master Value`         = transform_fmt_amt_chr(.data$.m_ce),
      `Ext. Cost (2024 AUD)` = transform_fmt_amt_chr(.data$.i_cost),
      `Ext. Outcome`         = transform_fmt_amt_chr(.data$.i_out),
      `Ext. Implied (Src)`   = transform_fmt_amt_chr(.data$ext_imp_src_yr),
      `Implied Ratio`        = transform_fmt_num_chr(.data$Aud_Implied, 3L),
      `Official Factor`      = transform_fmt_num_chr(dplyr::coalesce(.data$Aud_Official, .data$Health_Factor_S3), 3L),
      `Rel. Diff`            = ifelse(is.na(.data$Aud_Rel_Diff), "—", sprintf("%.1f%%", 100 * .data$Aud_Rel_Diff)),
      `Match Method`         = dplyr::coalesce(.data$Match_Via, "Row-level cost flag"),
      `Plain Explanation`    = .data$Row_Check_Note,
      `Original Extract`     = dplyr::coalesce(.data$Source_Extract, "—")
    )
  } else {
    dplyr::tibble()
  }

  comp_display_tb <- dplyr::bind_rows(comp_matched_tb, unmatched_disp_tb)
  if (nrow(comp_display_tb) > 0L) {
    comp_display_tb <- comp_display_tb |>
      dplyr::mutate(.ord = match(.data$`Check Status`, sev_ord)) |>
      dplyr::arrange(.data$.ord, .data$`Author / Year`, .data$`Row Ref`) |>
      dplyr::select(-".ord")
  }

  # Paper-level index table (strictly currency/price-year index health — NOT flipped by row sign-flips)
  paper_idx_tb <- base_p_tb |>
    dplyr::left_join(n_rows_by_id,   by = "Study_ID") |>
    dplyr::left_join(pending_by_id,  by = "Study_ID") |>
    dplyr::left_join(mismatch_by_id, by = "Study_ID") |>
    dplyr::mutate(
      has_pending_row_lgl = dplyr::coalesce(.data$has_pending_row_lgl, FALSE),
      Health_Fallback_lgl = dplyr::coalesce(.data$Health_Fallback_lgl, FALSE),
      n_row_high          = dplyr::coalesce(.data$n_row_high, 0L),
      n_row_med           = dplyr::coalesce(.data$n_row_med, 0L),
      is_missing_idx      = .data$Health_Index_Status == "Missing" | .data$General_Index_Status == "Missing" |
        .data$Conv_Factor_Source == "Pending_Official_PPP_CPI" | .data$has_pending_row_lgl,
      is_proj_cagr        = grepl("^Projected", .data$Health_Index_Status) | grepl("^Projected", .data$General_Index_Status),
      is_emp_unsafe       = .data$Emp_Safe_raw %in% FALSE,
      Index_Status        = dplyr::case_when(
        .data$is_missing_idx ~ "High - Missing Index",
        .data$is_proj_cagr   ~ "Medium - Projected Index",
        .data$is_emp_unsafe  ~ "Medium - Empirical Spread",
        .data$Health_Fallback_lgl ~ "Low - Fallback Index",
        TRUE                 ~ "OK - Official Observed"
      ),
      Index_Summary       = mapply(function(miss, proj, emp, fb, hs) {
        parts <- character(0)
        if (isTRUE(miss)) parts <- c(parts, "Official PPP/CPI index missing (Pending_Official_PPP_CPI)")
        if (isTRUE(emp))  parts <- c(parts, "Empirical conversion differs from official health factor or spreads across rows")
        if (isTRUE(proj)) parts <- c(parts, paste0("1-year projected index (", hs, ")"))
        if (isTRUE(fb))   parts <- c(parts, "Health-specific index unavailable; alternate/general index fallback used")
        if (length(parts) == 0L) "Official observed PPP/CPI index" else paste(parts, collapse = " | ")
      }, .data$is_missing_idx, .data$is_proj_cagr, .data$is_emp_unsafe, .data$Health_Fallback_lgl,
      .data$Health_Index_Status, USE.NAMES = FALSE)
    )

  stopifnot("paper_idx_tb must have exactly 1 row per Study_ID" = !anyDuplicated(paper_idx_tb$Study_ID))

  idx_ord <- c("High - Missing Index", "Medium - Projected Index", "Medium - Empirical Spread", "Low - Fallback Index", "OK - Official Observed")
  papers_display_tb <- paper_idx_tb |>
    dplyr::mutate(.ro = match(.data$Index_Status, idx_ord)) |>
    dplyr::arrange(.data$.ro, dplyr::desc(.data$n_row_high), .data$Author_Year) |>
    dplyr::transmute(
      `Index Status`       = .data$Index_Status,
      `Author / Year`      = .data$Author_Year,
      `Study ID`           = .data$Study_ID,
      `Comparisons`        = .data$Comparisons,
      `Row Mismatches`     = ifelse(.data$n_row_high + .data$n_row_med > 0L,
                                    paste0(.data$n_row_high, " H / ", .data$n_row_med, " M"), "0"),
      `Country`            = .data$Country,
      `Currency (Src)`     = .data$Source_Currency,
      `Price Year`         = .data$Source_Price_Year,
      `Target`             = .data$Target_Curr_Yr,
      `Health Index`       = .data$Health_Index_Status,
      `Fallback Used`      = ifelse(.data$Health_Fallback_lgl, "Yes", "No"),
      `General Index`      = .data$General_Index_Status,
      `Health Factor`      = transform_fmt_num_chr(.data$Health_Factor_S3, 3L),
      `Empirical Factor`   = transform_fmt_num_chr(.data$Emp_Factor, 3L),
      `Empirical Spread`   = ifelse(is.na(.data$Emp_Rel_Spread), "—", sprintf("%.1f%%", 100 * .data$Emp_Rel_Spread)),
      `Empirical Safe`     = dplyr::case_when(is.na(.data$Emp_Safe_raw) ~ "n/a", .data$Emp_Safe_raw ~ "Yes", TRUE ~ "No"),
      `Index Summary`      = .data$Index_Summary
    )

  paper_index_flags_tb <- dplyr::transmute(
    paper_idx_tb, Study_ID, Index_Status, Index_Summary
  )

  # Informational Harmonisation_Flag breakdown
  raw_h <- get_safe_col_chr(cl_tb, "Harmonisation_Flag")
  toks  <- unlist(strsplit(raw_h[!is.na(raw_h) & nzchar(raw_h)], ";\\s*"))
  harm_summary_tb <- if (length(toks) > 0L) {
    dplyr::tibble(Flag = toks) |>
      dplyr::count(.data$Flag, name = "Rows", sort = TRUE) |>
      dplyr::mutate(
        `Plain Meaning` = dplyr::case_when(
          .data$Flag == "CE_PRESERVED_REVIEWER_CONVERSION"        ~ "Info: Summary AUD CE value kept as-is (not overwritten by cost converter).",
          .data$Flag == "COST_PT_HEALTH_PPP_CPI"                  ~ "Info: Point cost converted using official health PPP/CPI index.",
          .data$Flag == "COST_CI_HEALTH_PPP_CPI"                  ~ "Info: Cost CI converted using official health PPP/CPI index.",
          .data$Flag == "COST_PT_GENERAL_GDP_CPI"                 ~ "Note: Point cost converted using general GDP/CPI rather than health CPI.",
          .data$Flag == "COST_CI_GENERAL_GDP_CPI"                 ~ "Note: Cost CI converted using general GDP/CPI rather than health CPI.",
          .data$Flag == "COST_PT_SOCIETAL_DECOMPOSED_CPI_ONLY"    ~ "Info: Societal cost decomposed and converted with CPI-only components.",
          .data$Flag == "COST_PT_SOCIETAL_DECOMPOSED_PPP_AND_CPI" ~ "Info: Societal cost decomposed and converted with PPP + CPI components.",
          .data$Flag == "SOCIETAL_CI_APPROX_GENERAL_INDEX"        ~ "Approx: Societal cost CI converted using an approximate general index.",
          .data$Flag == "SOCIETAL_CI_BLENDED_FACTOR"              ~ "Approx: Societal cost CI converted using a blended factor.",
          TRUE                                                    ~ "Pipeline conversion metadata tag."
        )
      )
  } else {
    dplyr::tibble()
  }

  list(
    row_checks_tb        = row_checks_tb,
    paper_index_flags_tb = paper_index_flags_tb,
    comp_display_tb      = comp_display_tb,
    papers_display_tb    = papers_display_tb,
    harm_summary_tb      = harm_summary_tb,
    n_row_high           = if ("Check Status" %in% names(comp_display_tb)) sum(comp_display_tb[["Check Status"]] == "High - Master/Ext. Mismatch") else 0L,
    n_row_med            = if ("Check Status" %in% names(comp_display_tb)) sum(comp_display_tb[["Check Status"]] == "Medium - Source Diff") else 0L,
    n_idx_high           = sum(paper_idx_tb$Index_Status == "High - Missing Index"),
    n_idx_med            = sum(paper_idx_tb$Index_Status %in% c("Medium - Projected Index", "Medium - Empirical Spread")),
    n_idx_low            = sum(paper_idx_tb$Index_Status == "Low - Fallback Index"),
    has_aud_rows         = has_aud_rows
  )
}

# ---- Transform: Reviewer Base Tibble ----

#' Transform tagged cohort tibble into a reviewer-facing base tibble
#' @param tagged_tb Tibble from `make_ee_type_filter_ls()$tagged_tb`.
#' @param src_ctx_tb Tibble from `get_source_context_tb()`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param conv_ls Output list from `make_currency_conv_ls()`.
#' @param is_intl_1L Logical; `TRUE` for International cohort.
#' @param intl_gt_high_not_ce_1L_lgl Logical; Table D Note 1 toggle passed to `add_official_ce_qa_tb()`.
#' @param prio_tb Optional priority-perspective tibble (Australia only).
#' @return Clean reviewer-facing tibble with 1:1 row parity to `tagged_tb`.
transform_reviewer_base_tb <- function(tagged_tb,
                                       src_ctx_tb,
                                       author_year_tb,
                                       conv_ls,
                                       is_intl_1L                 = TRUE,
                                       intl_gt_high_not_ce_1L_lgl = TRUE,
                                       prio_tb                    = NULL) {
  qa_tb <- add_official_ce_qa_tb(
    tb                         = tagged_tb,
    is_intl_1L                 = is_intl_1L,
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl
  )
  qa_k   <- transform_row_key_tb(qa_tb)
  sr_chr <- get_safe_col_chr(qa_tb, ".summary_row_id", NA_character_)
  ro_chr <- get_safe_col_chr(qa_tb, ".src_row_ord", NA_character_)
  ref_chr <- ifelse(!is.na(ro_chr), paste0("S", sr_chr, " / #", ro_chr), paste0("S", sr_chr))

  in_prio_chr <- if (!is.null(prio_tb)) {
    k_prio <- transform_row_key_tb(prio_tb)
    ifelse(paste(qa_k$.k, qa_k$.kd, sep = "###") %in% paste(k_prio$.k, k_prio$.kd, sep = "###"), "Yes", "No")
  } else {
    rep("Yes", nrow(qa_tb))
  }

  parser_flag_chr <- dplyr::case_when(
    qa_tb[["Range_In_CI_lgl"]] & qa_tb[["Prob_Missed_lgl"]] ~ "Range in CI; Missed prob",
    qa_tb[["Range_In_CI_lgl"]]                              ~ "Range stored in CI cols",
    qa_tb[["Prob_Missed_lgl"]]                              ~ "Probability text not parsed",
    TRUE                                                    ~ "None"
  )

  out_tb <- dplyr::tibble(
    .k                 = qa_k[[".k"]],
    .kd                = qa_k[[".kd"]],
    Study_ID           = as.character(qa_tb[["Paper_id"]]),
    .summary_row_id    = sr_chr,
    Ref_Code           = ref_chr,
    Perspective        = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Perspective")), "Unspecified"),
    Time_Horizon       = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Time_Horizon")), "Not stated"),
    Intervention       = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Intervention")), "Not stated"),
    Comparator         = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Comparator")), "Not stated"),
    Outcome_Measure    = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Outcome_Measure")), "Not stated"),
    Statistic_Type     = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Statistic_Type")), "Not stated"),
    Source_Currency    = dplyr::coalesce(get_safe_col_chr(qa_tb, "Source_Currency"), "—"),
    EE_Type            = transform_ee_label_chr(get_safe_col_chr(qa_tb, "EE_Type_Detail")),
    EE_Detail_Raw      = get_safe_col_chr(qa_tb, "EE_Type_Detail"),
    Extracted_Result   = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Result_Text")), "(blank)"),
    Reviewer_Verdict   = transform_verdict_label_chr(get_safe_col_chr(qa_tb, "CE_Code_Reviewer")),
    Auto_Verdict       = transform_verdict_label_chr(qa_tb[["CE_Algo_Fixed"]]),
    Auto_Verdict_Short = transform_verdict_label_chr(qa_tb[["CE_Algo_Fixed"]], short_lgl = TRUE),
    CE_QA_Detail       = qa_tb[["CE_QA_Detail"]],
    CE_Match_Tier      = qa_tb[["CE_Match_Tier"]],
    Range_In_CI_lgl    = qa_tb[["Range_In_CI_lgl"]],
    Prob_Missed_lgl    = qa_tb[["Prob_Missed_lgl"]],
    Parser_Flag        = parser_flag_chr,
    Kept_CUA_Rule      = ifelse(dplyr::coalesce(qa_tb[[".keep_ee_lgl"]], TRUE), "Kept", "Dropped (CUA kept)"),
    Inferred_CUA_lgl   = dplyr::coalesce(qa_tb[[".inherited_cua"]], FALSE),
    In_Priority_View   = in_prio_chr,
    .key_strict        = paste(
      as.character(qa_tb[["Paper_id"]]),
      dplyr::coalesce(sr_chr, "<NA>"),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Final_Intervention"), "<NA>"))),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Final_Comparator"), "<NA>"))),
      transform_horizon_safe_chr(get_safe_col_chr(qa_tb, "Time_Horizon")),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Perspective"), "<NA>"))),
      sep = "||"
    ),
    .key_relaxed       = paste(
      as.character(qa_tb[["Paper_id"]]),
      dplyr::coalesce(sr_chr, "<NA>"),
      transform_horizon_safe_chr(get_safe_col_chr(qa_tb, "Time_Horizon")),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Perspective"), "<NA>"))),
      sep = "||"
    )
  ) |>
    dplyr::left_join(dplyr::select(src_ctx_tb, "Paper_id", ".summary_row_id", "Source_Extract"),
                     by = c("Study_ID" = "Paper_id", ".summary_row_id" = ".summary_row_id")) |>
    dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
    dplyr::left_join(conv_ls$paper_index_flags_tb, by = "Study_ID") |>
    dplyr::left_join(conv_ls$row_checks_tb, by = c(".k", ".kd")) |>
    dplyr::mutate(
      Author_Year      = dplyr::coalesce(.data$Author_Year, paste0("Study ", .data$Study_ID)),
      Source_Extract   = dplyr::coalesce(.data$Source_Extract, "—"),
      Index_Status     = dplyr::coalesce(.data$Index_Status, "OK - Official Observed"),
      Row_Check_Status = dplyr::coalesce(.data$Row_Check_Status, "OK - No Flags"),
      Row_Check_Note   = dplyr::coalesce(.data$Row_Check_Note, "No comparison-level conversion issue flagged.")
    )

  stopifnot("Row count changed during reviewer base join" = nrow(out_tb) == nrow(tagged_tb))
  out_tb
}

# ---- Calculate ----

#' Calculate reviewer-facing scope summary row (8 columns, current Auto Verdict only)
#' @param tb Reviewer base tibble subset.
#' @param scope_1L_chr Plain-English description of this dataset view.
#' @return One-row tibble.
calculate_scope_row_tb <- function(tb, scope_1L_chr) {
  n_exact  <- sum(tb[["CE_Match_Tier"]] == "Exact Match (Tables A-D)")
  n_band   <- sum(tb[["CE_Match_Tier"]] == "Within no-CI band (verify paper)")
  n_dis    <- sum(tb[["CE_Match_Tier"]] == "Disagreement (check source)")
  n_unit_c <- sum(tb[["CE_Match_Tier"]] %in% c("Missing outcome unit (check source)", "Table C: natural unit (reviewer judgement)"))
  n_other  <- nrow(tb) - n_exact - n_band - n_dis - n_unit_c

  dplyr::tibble(
    `Dataset View`         = scope_1L_chr,
    `Studies`              = dplyr::n_distinct(tb[["Study_ID"]]),
    `Comparisons`          = nrow(tb),
    `Exact Match`          = sprintf("%d (%.1f%%)", n_exact, 100 * n_exact / nrow(tb)),
    `No-CI Band`           = sprintf("%d (%.1f%%)", n_band,  100 * n_band  / nrow(tb)),
    `Disagreements`        = sprintf("%d (%.1f%%)", n_dis,   100 * n_dis   / nrow(tb)),
    `Missing Unit / Tab C` = n_unit_c,
    `ROI / Neg / Unscored` = n_other
  )
}

#' Calculate Reviewer x Auto Verdict confusion matrix counts
#' @param tb Reviewer base tibble.
#' @return Named list with `rows`, `cols`, and count matrix `mat`.
calculate_confusion_mat_ls <- function(tb) {
  v_ord <- c("CE", "Marginally CE", "Not CE", "Uncertain", "ROI > 1 (Check CM)", "Check w/ Cathy", "Unscored / NA")
  r_vals <- tb[["Reviewer_Verdict"]]
  c_vals <- tb[["Auto_Verdict_Short"]]
  r_lvls <- c(intersect(v_ord, unique(r_vals)), setdiff(sort(unique(r_vals)), v_ord))
  c_lvls <- c(intersect(v_ord, unique(c_vals)), setdiff(sort(unique(c_vals)), v_ord))
  tab <- table(factor(r_vals, levels = r_lvls), factor(c_vals, levels = c_lvls))
  list(rows = r_lvls, cols = c_lvls, mat = unclass(tab))
}

#' Calculate tier comparison table (Tab 3 summary)
#' @param tb Reviewer base tibble.
#' @return Tibble summarising every `CE_Match_Tier` with plain-English meaning.
calculate_tier_summary_tb <- function(tb) {
  ord_chr <- c(
    "Disagreement (check source)",
    "Negative ICER (check quadrant)",
    "Missing outcome unit (check source)",
    "Within no-CI band (verify paper)",
    "Table C: natural unit (reviewer judgement)",
    "Manual judgement requested (Table A ROI > 1)",
    "Exact Match (Tables A-D)",
    "Unscored (NA / Not reported)"
  )
  tb |>
    dplyr::count(.data$CE_Match_Tier, name = "Comparisons") |>
    dplyr::mutate(
      Share  = sprintf("%.1f%%", 100 * .data$Comparisons / nrow(tb)),
      .ord   = match(.data$CE_Match_Tier, ord_chr),
      `What It Means` = dplyr::case_when(
        .data$CE_Match_Tier == "Disagreement (check source)"                  ~ "Outside Tables A–D and outside the no-CI point-estimate band. Highest-priority source check.",
        .data$CE_Match_Tier == "Negative ICER (check quadrant)"               ~ "Negative numeric ICER without explicit dominance/SW wording. Verify SE vs. NW quadrant in source.",
        .data$CE_Match_Tier == "Missing outcome unit (check source)"          ~ "No utility or natural-unit outcome label detected; confirm whether Table A or Table C applies.",
        .data$CE_Match_Tier == "Within no-CI band (verify paper)"             ~ "No 95% CI or probability extracted (so Auto Verdict defaults to Uncertain), and reviewer verdict sits inside the allowable point-estimate band.",
        .data$CE_Match_Tier == "Table C: natural unit (reviewer judgement)"   ~ "Non-dominant/non-dominated natural-unit CEA; Table C marks Uncertain pending reviewer judgement.",
        .data$CE_Match_Tier == "Manual judgement requested (Table A ROI > 1)" ~ "Table A instructs reviewers to read the paper and check with CM (not treated as an error).",
        .data$CE_Match_Tier == "Exact Match (Tables A-D)"                     ~ "Reviewer verdict matches the Tables A–D Auto Verdict verbatim.",
        TRUE                                                                  ~ "Missing result text, 'Not reported', or missing numeric estimate."
      )
    ) |>
    dplyr::arrange(.data$.ord) |>
    dplyr::select(`Assessment Tier` = "CE_Match_Tier", "Comparisons", "Share", "What It Means")
}

# ---- Make: Content Tables ----

#' Make unified Priority Issues queue (one row per study/comparison — zero concatenated IDs)
#' @param cohort_1L_chr `"International"` or `"Australia"`.
#' @param base_tb Clean reviewer base tibble.
#' @param conv_ls Output from `make_currency_conv_ls()`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @return Sorted reviewer-facing triage tibble.
make_priority_issues_tb <- function(cohort_1L_chr, base_tb, conv_ls, author_year_tb) {
  ay_note <- function(id_1L) {
    r <- author_year_tb[author_year_tb$Study_ID == id_1L, , drop = FALSE]
    if (nrow(r) == 1L && !is.na(r$Author_Year_Meta) && !is.na(r$Author_Year_Src) &&
        r$Author_Year_Meta != r$Author_Year_Src) {
      sprintf("Metadata table lists '%s', while extraction sheet lists '%s'.", r$Author_Year_Meta, r$Author_Year_Src)
    } else {
      "Author/Year citation text differs slightly between the study metadata table and the extraction sheet."
    }
  }

  manual_tb <- if (cohort_1L_chr == "International") {
    dplyr::tribble(
      ~Priority, ~Issue_Type, ~Study_ID, ~Ref_Code, ~What_We_Noticed, ~Suggested_Action,
      "High - Check Source", "Missing outcome label (parser)", "5380", "S320",
      "The original summary lists both cost per QALY and cost per point improved on the RTSHIA scale, but the RTSHIA label was dropped during extraction—making two rows look like duplicate 'Dominant' QALY results.",
      "Confirm the two extra 'Dominant' rows belong to RTSHIA (natural-unit CEA) rather than QALY. Relabel in the extraction sheet if publishing metric-level counts.",
      "High - Check Source", "Perspective & outcome check", "5426", "S218",
      "Original summary separates 'Partial societal' (Dominant) from 'Societal' ($1.48M / $1.11M), but all four rows read 'Societal'. Also verify why '$ per QALY gained: $1,480,075' carries reviewer verdict 'CE' and whether 'CWLY' is a utility metric.",
      "Restore 'Partial societal' if needed, confirm the '$1,480,075' CE verdict in the source paper, and clarify CWLY.",
      "High - Check Source", "Missing outcome unit", "5541", "S200",
      "Summary says 'ICER: Cost-saving; ROI: 1.7' with no outcome unit. Both rows were kept so nothing was dropped on an assumption.",
      "Check the paper to confirm the ICER outcome unit and whether the ROI row represents the same evaluation.",
      "High - Check Source", "Missing outcome unit", "5949", "S361",
      "Summary lists ICER and INMB values for Healthcare and Societal perspectives without naming the outcome unit. All rows were kept safely.",
      "Check the paper to confirm whether the ICER is cost per QALY (making paired INMB rows redundant).",
      "Medium - Review", "Label bleed / comparator", "6259", "S38",
      "Two net-benefit rows compare 'Online CBT vs individual CBT' with truncated intervention names, distinct from 'vs No intervention' QALY rows. They were kept separate.",
      "Confirm the truncated labels read clearly before exporting study-level tables.",
      "Low - Info / Resolved", "Currency symbol fix", "5604", "S11",
      "A 'EUR per treatment responder' row was previously misread as an unlabelled Dominant ratio because the check only recognised '$'. Euro/pound/yen symbols are now recognised.",
      "No action needed—logged for transparency.",
      "Low - Info / Resolved", "'Not reported' stub", "5919", "S297-299",
      "Placeholder 'Not reported' ICER row was flagged so it no longer suppresses genuine net-benefit results in the same study.",
      "No action needed—logged for transparency.",
      "Low - Info / Resolved", "'Not reported' stub", "6307", "S201",
      "Placeholder 'Not reported' ICER row was flagged so it no longer suppresses genuine ROI results in the same study.",
      "No action needed—logged for transparency."
    )
  } else {
    dplyr::tribble(
      ~Priority, ~Issue_Type, ~Study_ID, ~Ref_Code, ~What_We_Noticed, ~Suggested_Action,
      "High - Check Source", "Missing reviewer code (3)", "438", "S3",
      "Summary column only assigns codes (1) and (2), leaving comparison '(3) FBT vs AFT: Dominant' without a reviewer verdict code (defaults to 'Uncertain').",
      "Check the source summary cell for this study and confirm the intended reviewer verdict for '(3) FBT vs AFT'.",
      "High - Check Source", "Author / Year mismatch", "449", "Citation",
      ay_note("449"),
      "Verify the correct citation wording so report tables and references match.",
      "High - Check Source", "Author / Year mismatch", "554", "Citation",
      ay_note("554"),
      "Verify the correct citation wording so report tables and references match.",
      "High - Check Source", "Author / Year mismatch", "660", "Citation",
      ay_note("660"),
      "Verify the correct citation wording so report tables and references match.",
      "Medium - Review", "Numbering restart on NMB block", "504", "S27",
      "Extracted item numbers restart (1, 2, 1, 2). First two ICER rows match codes (1) and (2); two net-benefit rows were conservatively marked 'Uncertain' (and drop cleanly under the CUA rule).",
      "Confirm whether the reviewer intended the summary codes to apply only to the two ICER rows.",
      "Medium - Review", "Code marker typo: (6) vs (3)", "549", "S31",
      "On Trauma service for youths, Healthcare carries item marker '(6)' while Societal carries '(3)'. Both evaluate to 'Not CE', so no verdict changed.",
      "Verify whether '(6)' is a minor numbering typo in the source extraction sheet.",
      "Low - Info / Resolved", "Reinstated valid row", "435", "S20",
      "One valid Healthcare row was previously dropped by an overly strict conversion audit flag and has been restored to the locked dataset.",
      "No action needed—see the 'Audit History' tab for details.",
      "Low - Info / Resolved", "Reinstated valid rows", "549", "S31,34,39,41",
      "Four valid Healthcare rows were previously dropped by an overly strict conversion audit flag and have been restored to the locked dataset.",
      "No action needed—see the 'Audit History' tab for details."
    )
  }

  # Lookup context for each single-study manual note
  ctx_lookup <- function(id_1L) {
    sub <- dplyr::filter(base_tb, .data$Study_ID == id_1L)
    ay  <- get_first_nonblank_chr(author_year_tb$Author_Year[author_year_tb$Study_ID == id_1L], paste0("Study ", id_1L))
    if (nrow(sub) == 0L) return(list(ay = ay, persp = "—", interv = "—", ext = "—"))
    exts <- unique(sub$Source_Extract[sub$Source_Extract != "—"])
    list(
      ay     = ay,
      persp  = paste(sort(unique(sub$Perspective)), collapse = ", "),
      interv = paste(utils::head(sort(unique(sub$Intervention)), 2L), collapse = "; "),
      ext    = if (length(exts) > 0L) exts[1L] else "—"
    )
  }
  ctx_res <- lapply(manual_tb$Study_ID, ctx_lookup)
  manual_full_tb <- manual_tb |>
    dplyr::mutate(
      Author_Year      = vapply(ctx_res, `[[`, character(1L), "ay"),
      Intervention     = vapply(ctx_res, `[[`, character(1L), "interv"),
      Perspective      = vapply(ctx_res, `[[`, character(1L), "persp"),
      Extracted_Result = "See study rows / extract ->",
      Reviewer_Verdict = "—",
      Auto_Verdict     = "—",
      Source_Extract   = vapply(ctx_res, `[[`, character(1L), "ext"),
      Origin           = "Logged Review Note"
    )

  # Comparison-level Master vs. Extended mismatches (High/Medium directly tied to exact comparison!)
  comp_hi_med <- if (nrow(conv_ls$comp_display_tb) > 0L) {
    dplyr::filter(conv_ls$comp_display_tb, .data$`Check Status` %in% c("High - Master/Ext. Mismatch", "Medium - Source Diff"))
  } else {
    dplyr::tibble()
  }
  comp_issues_tb <- if (nrow(comp_hi_med) > 0L) {
    dplyr::tibble(
      Priority = ifelse(comp_hi_med$`Check Status` == "High - Master/Ext. Mismatch", "High - Check Source", "Medium - Review"),
      Issue_Type = ifelse(comp_hi_med$`Check Status` == "High - Master/Ext. Mismatch", "Master vs. Ext. mismatch", "Master vs. Ext. minor diff"),
      Author_Year      = comp_hi_med$`Author / Year`,
      Study_ID         = comp_hi_med$`Study ID`,
      Ref_Code         = comp_hi_med$`Row Ref`,
      Intervention     = comp_hi_med$Intervention,
      Perspective      = comp_hi_med$Perspective,
      Extracted_Result = paste0("Master: ", comp_hi_med$`Master Value`, " | Ext. implied: ", comp_hi_med$`Ext. Implied (Src)`),
      Reviewer_Verdict = "—",
      Auto_Verdict     = "—",
      What_We_Noticed  = comp_hi_med$`Plain Explanation`,
      Suggested_Action = "Verify Master summary and Extended incremental cost/outcome for this comparison in the source PDF.",
      Source_Extract   = comp_hi_med$`Original Extract`,
      Origin           = "Master vs. Ext. Check"
    )
  } else {
    dplyr::tibble()
  }

  # Paper-level currency/price-year index issues (strictly PPP/CPI/projected/fallback/empirical spread)
  idx_flagged <- conv_ls$papers_display_tb |>
    dplyr::filter(.data$`Index Status` != "OK - Official Observed")
  idx_issues_tb <- if (nrow(idx_flagged) > 0L) {
    dplyr::tibble(
      Priority = dplyr::case_when(
        idx_flagged$`Index Status` == "High - Missing Index" ~ "High - Check Source",
        idx_flagged$`Index Status` %in% c("Medium - Projected Index", "Medium - Empirical Spread") ~ "Medium - Review",
        TRUE ~ "Low - Info / Resolved"
      ),
      Issue_Type = dplyr::case_when(
        idx_flagged$`Index Status` == "High - Missing Index"      ~ "Currency index missing",
        idx_flagged$`Index Status` == "Medium - Projected Index"  ~ "Projected 1-yr index",
        idx_flagged$`Index Status` == "Medium - Empirical Spread" ~ "Empirical factor spread",
        TRUE                                                      ~ "Fallback index used"
      ),
      Author_Year      = idx_flagged$`Author / Year`,
      Study_ID         = idx_flagged$`Study ID`,
      Ref_Code         = paste0(idx_flagged$Comparisons, " row(s)"),
      Intervention     = "Paper-level index",
      Perspective      = paste0(idx_flagged$Country, " / ", idx_flagged$`Currency (Src)`, " ", idx_flagged$`Price Year`),
      Extracted_Result = "See Tab 4 (Study-Level Index) ->",
      Reviewer_Verdict = "—",
      Auto_Verdict     = "—",
      What_We_Noticed  = idx_flagged$`Index Summary`,
      Suggested_Action = dplyr::case_when(
        idx_flagged$`Index Status` == "High - Missing Index" ~ "Confirm official PPP/CPI series on Tab 4.",
        grepl("^Medium", idx_flagged$`Index Status`)         ~ "Review projected/empirical factor on Tab 4.",
        TRUE                                                 ~ "No urgent fix needed; noted for methods transparency."
      ),
      Source_Extract   = "Paper-level currency/price-year index check (see Tab 4)",
      Origin           = "Index Check"
    )
  } else {
    dplyr::tibble()
  }

  # Dynamic comparison-level flags (parser warnings, opposite CE vs Not CE, negative ICER, missing units, inferred CUA, unscored)
  dyn_tb <- base_tb |>
    dplyr::mutate(
      .hard_flip = (
        .data$CE_Match_Tier == "Disagreement (check source)" &
          ((.data$Reviewer_Verdict == "CE" & .data$Auto_Verdict == "Not CE") |
             (.data$Reviewer_Verdict == "Not CE" & .data$Auto_Verdict == "CE"))
      )
    ) |>
    dplyr::filter(
      .data$Range_In_CI_lgl |
        .data$Prob_Missed_lgl |
        .data$.hard_flip |
        .data$CE_Match_Tier %in% c("Negative ICER (check quadrant)", "Missing outcome unit (check source)", "Unscored (NA / Not reported)") |
        .data$Inferred_CUA_lgl |
        .data$EE_Detail_Raw == "Not_Reported"
    ) |>
    dplyr::mutate(
      Priority = dplyr::case_when(
        .data$Range_In_CI_lgl | .data$Prob_Missed_lgl | .data$.hard_flip |
          .data$CE_Match_Tier == "Negative ICER (check quadrant)" ~ "High - Check Source",
        .data$CE_Match_Tier %in% c("Missing outcome unit (check source)", "Unscored (NA / Not reported)") |
          .data$Inferred_CUA_lgl ~ "Medium - Review",
        TRUE ~ "Low - Info / Resolved"
      ),
      Issue_Type = dplyr::case_when(
        .data$Range_In_CI_lgl                                        ~ "Parser: Range in CI columns",
        .data$Prob_Missed_lgl                                        ~ "Parser: Probability text missed",
        .data$.hard_flip                                             ~ "Opposite verdict (CE vs Not CE)",
        .data$CE_Match_Tier == "Negative ICER (check quadrant)"      ~ "Negative ICER — check quadrant",
        .data$CE_Match_Tier == "Missing outcome unit (check source)" ~ "Missing outcome unit (ICER)",
        .data$Inferred_CUA_lgl                                       ~ "Inferred CUA (check outcome)",
        .data$EE_Detail_Raw == "Not_Reported"                        ~ "'Not reported' text",
        TRUE                                                         ~ "Unscored / missing numeric info"
      ),
      What_We_Noticed = dplyr::case_when(
        .data$Range_In_CI_lgl                                        ~ "Extracted text shows a numeric range (e.g., 'X to Y') without '95%' or 'CI', yet CI lower/upper columns were populated.",
        .data$Prob_Missed_lgl                                        ~ "Text mentions probability/chance of CE, but the parsed CE probability field is blank.",
        .data$.hard_flip                                             ~ "Human reviewer and Tables A–D Auto Verdict gave opposite CE vs. Not CE verdicts.",
        .data$CE_Match_Tier == "Negative ICER (check quadrant)"      ~ "Negative numeric ICER without explicit Dominant/SW label—could be SE (dominant) or NW (dominated).",
        .data$CE_Match_Tier == "Missing outcome unit (check source)" ~ "No QALY/DALY or natural-unit phrase detected; confirm whether Table A or Table C applies.",
        .data$Inferred_CUA_lgl                                       ~ "Unlabelled Dominant/Dominated row inferred as CUA because another CUA exists in the same study.",
        .data$EE_Detail_Raw == "Not_Reported"                        ~ "Result marked 'Not reported' in extraction; retained for completeness.",
        TRUE                                                         ~ "Missing numeric estimate or text prevents automated Tables A–D scoring."
      ),
      Suggested_Action = dplyr::case_when(
        .data$Range_In_CI_lgl                                        ~ "Confirm in the paper whether this is a deterministic range (not a 95% CI).",
        .data$Prob_Missed_lgl                                        ~ "Check the probability % in the summary extract and verify reviewer verdict against Table A.",
        .data$.hard_flip                                             ~ "Verify numeric value, sign, SW quadrant, and original reviewer note in the source extract/PDF.",
        .data$CE_Match_Tier == "Negative ICER (check quadrant)"      ~ "Check incremental cost and outcome signs in the paper to confirm quadrant.",
        .data$CE_Match_Tier == "Missing outcome unit (check source)" ~ "Check original summary/PDF for outcome unit (e.g., QALY vs. symptom score).",
        .data$Inferred_CUA_lgl                                       ~ "Confirm this Dominant/Dominated result truly measures QALYs/DALYs.",
        TRUE                                                         ~ "Confirm against original source extract."
      ),
      Origin = "Auto-Detected Flag"
    ) |>
    dplyr::select(
      "Priority", "Issue_Type", "Author_Year", "Study_ID", "Ref_Code", "Intervention", "Perspective",
      "Extracted_Result", "Reviewer_Verdict", Auto_Verdict = "Auto_Verdict_Short",
      "What_We_Noticed", "Suggested_Action", "Source_Extract", "Origin"
    )

  prio_ord  <- c("High - Check Source", "Medium - Review", "Low - Info / Resolved")
  orig_ord  <- c("Logged Review Note", "Master vs. Ext. Check", "Index Check", "Auto-Detected Flag")
  keep_cols <- names(dyn_tb)

  out_tb <- dplyr::bind_rows(
    dplyr::select(manual_full_tb, dplyr::all_of(keep_cols)),
    if (nrow(comp_issues_tb) > 0L) dplyr::select(comp_issues_tb, dplyr::all_of(keep_cols)) else dplyr::tibble(),
    if (nrow(idx_issues_tb)  > 0L) dplyr::select(idx_issues_tb,  dplyr::all_of(keep_cols)) else dplyr::tibble(),
    dyn_tb
  ) |>
    dplyr::mutate(.pord = match(.data$Priority, prio_ord), .oord = match(.data$Origin, orig_ord)) |>
    dplyr::arrange(.data$.pord, .data$.oord, .data$Issue_Type, .data$Author_Year, .data$Ref_Code) |>
    dplyr::select(-".pord", -".oord")

  dplyr::rename(
    out_tb,
    `Issue Type`               = "Issue_Type",
    `Author / Year`            = "Author_Year",
    `Study ID`                 = "Study_ID",
    `Row Ref`                  = "Ref_Code",
    `Extracted Result`         = "Extracted_Result",
    `Reviewer Verdict`         = "Reviewer_Verdict",
    `Auto Verdict`             = "Auto_Verdict",
    `What We Noticed`          = "What_We_Noticed",
    `Suggested Action`         = "Suggested_Action",
    `Original Summary Extract` = "Source_Extract",
    `Flag Source`              = "Origin"
  )
}

#' Make ranked summary of remaining true disagreements for Tab 3
#' @param base_tb Clean reviewer base tibble.
#' @return Summary tibble sorted by descending count.
make_disagreement_summary_tb <- function(base_tb) {
  diff_tb <- dplyr::filter(base_tb, .data$CE_Match_Tier == "Disagreement (check source)")
  if (nrow(diff_tb) == 0L) return(dplyr::tibble())
  diff_tb |>
    dplyr::count(Pattern = paste0("Auto: ", .data$CE_QA_Detail, "  |  Reviewer: ", .data$Reviewer_Verdict), name = "Comparisons") |>
    dplyr::arrange(dplyr::desc(.data$Comparisons)) |>
    dplyr::mutate(`Share of Disagreements` = sprintf("%.1f%%", 100 * .data$Comparisons / sum(.data$Comparisons)))
}

#' Make non-exact comparison review table for Tab 3 (all tiers except Exact Match, disagreements first)
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `In Priority View` filter column (Australia).
#' @return Clean reviewer-facing tibble.
make_ce_check_tb <- function(base_tb, show_priority_col_lgl = FALSE) {
  tier_ord <- c(
    "Disagreement (check source)",
    "Negative ICER (check quadrant)",
    "Missing outcome unit (check source)",
    "Within no-CI band (verify paper)",
    "Table C: natural unit (reviewer judgement)",
    "Manual judgement requested (Table A ROI > 1)",
    "Unscored (NA / Not reported)"
  )
  df <- base_tb |>
    dplyr::filter(.data$CE_Match_Tier != "Exact Match (Tables A-D)") |>
    dplyr::mutate(
      .tord = match(.data$CE_Match_Tier, tier_ord),
      .flip = (
        .data$CE_Match_Tier == "Disagreement (check source)" &
          ((.data$Reviewer_Verdict == "CE" & .data$Auto_Verdict == "Not CE") |
             (.data$Reviewer_Verdict == "Not CE" & .data$Auto_Verdict == "CE"))
      )
    ) |>
    dplyr::arrange(.data$.tord, dplyr::desc(.data$.flip), .data$Author_Year, .data$Ref_Code)

  out_tb <- dplyr::tibble(
    `Assessment Tier`          = df[["CE_Match_Tier"]],
    `Author / Year`            = df[["Author_Year"]],
    `Study ID`                 = df[["Study_ID"]],
    `Row Ref`                  = df[["Ref_Code"]],
    `Intervention`             = df[["Intervention"]],
    `Reviewer Verdict`         = df[["Reviewer_Verdict"]],
    `Auto Verdict`             = df[["Auto_Verdict_Short"]],
    `QA Detail (Tables A-D)`   = df[["CE_QA_Detail"]],
    `Parser Flag`              = df[["Parser_Flag"]],
    `Master/Ext. Check`        = df[["Row_Check_Status"]],
    `Perspective`              = df[["Perspective"]],
    `EE Type`                  = df[["EE_Type"]],
    `Currency (Src)`           = df[["Source_Currency"]],
    `Extracted Result`         = df[["Extracted_Result"]],
    `Original Summary Extract` = df[["Source_Extract"]]
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `In Priority View` = df[["In_Priority_View"]], .after = "Perspective")
  }
  out_tb
}

#' Make Overlapping Metrics table showing dropped rows next to kept CUA comparisons
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `In Priority View` column (Australia).
#' @return Clean tibble of dropped and inferred-CUA rows.
make_overlap_review_tb <- function(base_tb, show_priority_col_lgl = FALSE) {
  kept_cua_strict <- base_tb |>
    dplyr::filter(.data$Kept_CUA_Rule == "Kept", grepl("^CUA", .data$EE_Type)) |>
    dplyr::group_by(.data$.key_strict) |>
    dplyr::summarise(
      kept_strict_txt = paste(unique(paste0(.data$EE_Type, ": ", .data$Extracted_Result, " [", .data$Reviewer_Verdict, "]")), collapse = " ;; "),
      .groups = "drop"
    )
  kept_cua_relaxed <- base_tb |>
    dplyr::filter(.data$Kept_CUA_Rule == "Kept", grepl("^CUA", .data$EE_Type)) |>
    dplyr::group_by(.data$.key_relaxed) |>
    dplyr::summarise(
      kept_relaxed_txt = paste(unique(paste0(.data$EE_Type, ": ", .data$Extracted_Result, " [", .data$Reviewer_Verdict, "]")), collapse = " ;; "),
      .groups = "drop"
    )

  ov_tb <- base_tb |>
    dplyr::filter(.data$Kept_CUA_Rule != "Kept" | .data$Inferred_CUA_lgl) |>
    dplyr::left_join(kept_cua_strict,  by = ".key_strict") |>
    dplyr::left_join(kept_cua_relaxed, by = ".key_relaxed") |>
    dplyr::mutate(
      Action_Status = ifelse(.data$Kept_CUA_Rule != "Kept", "Dropped (CUA kept)", "Kept — Inferred CUA"),
      Kept_Alongside = dplyr::case_when(
        .data$Kept_CUA_Rule == "Kept"  ~ "Retained itself (check outcome unit — no unit stated on row)",
        !is.na(.data$kept_strict_txt)  ~ .data$kept_strict_txt,
        !is.na(.data$kept_relaxed_txt) ~ paste0("(same study row & horizon) ", .data$kept_relaxed_txt),
        TRUE                           ~ "See study rows in Full Dataset tab"
      )
    ) |>
    dplyr::arrange(.data$Action_Status, .data$Author_Year, .data$Ref_Code)

  out_tb <- dplyr::tibble(
    `Status`                         = ov_tb[["Action_Status"]],
    `Author / Year`                  = ov_tb[["Author_Year"]],
    `Study ID`                       = ov_tb[["Study_ID"]],
    `Row Ref`                        = ov_tb[["Ref_Code"]],
    `Intervention`                   = ov_tb[["Intervention"]],
    `Perspective`                    = ov_tb[["Perspective"]],
    `Time Horizon`                   = ov_tb[["Time_Horizon"]],
    `EE Type`                        = ov_tb[["EE_Type"]],
    `Statistic`                      = ov_tb[["Statistic_Type"]],
    `Extracted Result`               = ov_tb[["Extracted_Result"]],
    `Reviewer Verdict`               = ov_tb[["Reviewer_Verdict"]],
    `Auto Verdict`                   = ov_tb[["Auto_Verdict_Short"]],
    `Kept Result in Same Comparison` = ov_tb[["Kept_Alongside"]]
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `In Priority View` = ov_tb[["In_Priority_View"]], .after = "Perspective")
  }
  out_tb
}

#' Make International verdict-realignment audit history tibble (current Auto Verdict only)
#' @param intl_curr_tb Locked `intl_fix3$classified_tb`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param intl_prev_obj Prior baseline list or tibble (`intl_tb` / `intl_all_persp`).
#' @param intl_gt_high_not_ce_1L_lgl Logical; Table D Note 1 toggle.
#' @return Plain-English audit history tibble.
make_intl_change_history_tb <- function(intl_curr_tb,
                                        author_year_tb,
                                        intl_prev_obj              = NULL,
                                        intl_gt_high_not_ce_1L_lgl = TRUE) {
  if (is.null(intl_prev_obj)) return(dplyr::tibble())
  prev_tb <- if (is.list(intl_prev_obj) && "classified_tb" %in% names(intl_prev_obj)) {
    intl_prev_obj[["classified_tb"]]
  } else {
    intl_prev_obj
  }
  curr_qa <- add_official_ce_qa_tb(intl_curr_tb, is_intl_1L = TRUE, intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl)
  curr_k  <- transform_row_key_tb(curr_qa)
  prev_k  <- transform_row_key_tb(prev_tb)

  if (!"CE_Code_Reviewer" %in% names(curr_k) || !"CE_Code_Reviewer" %in% names(prev_k)) return(dplyr::tibble())
  curr_k$CE_Code_Reviewer <- as.character(curr_k$CE_Code_Reviewer)
  prev_k$CE_Code_Reviewer <- as.character(prev_k$CE_Code_Reviewer)

  meta_chr <- intersect(
    c("Paper_id", ".summary_row_id", ".src_row_ord", "Final_Intervention", "Perspective", "Time_Horizon",
      "Final_Result_Text", "CE_Algo_Fixed", "CE_Match_Tier"),
    names(curr_k)
  )
  j_tb <- dplyr::inner_join(
    dplyr::select(prev_k, ".k", ".kd", CE_Code_Reviewer_Prev = "CE_Code_Reviewer"),
    dplyr::select(curr_k, ".k", ".kd", CE_Code_Reviewer_Curr = "CE_Code_Reviewer", dplyr::all_of(meta_chr)),
    by = c(".k", ".kd")
  )
  chg_lgl <- dplyr::coalesce(j_tb$CE_Code_Reviewer_Prev, "<NA>") != dplyr::coalesce(j_tb$CE_Code_Reviewer_Curr, "<NA>")
  f_tb <- j_tb[chg_lgl, , drop = FALSE]
  if (nrow(f_tb) == 0L) return(dplyr::tibble())

  sr_v <- get_safe_col_chr(f_tb, ".summary_row_id")
  ro_v <- get_safe_col_chr(f_tb, ".src_row_ord")

  dplyr::tibble(
    `Change Type`       = "Verdict Realigned",
    Study_ID            = as.character(f_tb[["Paper_id"]]),
    `Row Ref`           = ifelse(!is.na(ro_v), paste0("S", sr_v, " / #", ro_v), paste0("S", sr_v)),
    `Intervention`      = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Final_Intervention")), "Not stated"),
    `Perspective`       = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Perspective")), "Unspecified"),
    `Time Horizon`      = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Time_Horizon")), "Not stated"),
    `Extracted Result`  = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Final_Result_Text")), "(blank)"),
    `Previous Verdict`  = transform_verdict_label_chr(f_tb[["CE_Code_Reviewer_Prev"]]),
    `Updated Verdict`   = transform_verdict_label_chr(f_tb[["CE_Code_Reviewer_Curr"]]),
    `Auto Verdict`      = transform_verdict_label_chr(get_safe_col_chr(f_tb, "CE_Algo_Fixed"), short_lgl = TRUE),
    `Assessment Tier`   = dplyr::coalesce(get_safe_col_chr(f_tb, "CE_Match_Tier"), "Unscored"),
    `Plain Explanation` = "Corrected reviewer-code alignment after guarding against item-numbering restarts within multi-result summary cells."
  ) |>
    dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
    dplyr::select(
      "Change Type", `Author / Year` = "Author_Year", `Study ID` = "Study_ID",
      "Row Ref", "Intervention", "Perspective", "Time Horizon", "Extracted Result",
      "Previous Verdict", "Updated Verdict", "Auto Verdict", "Assessment Tier", "Plain Explanation"
    ) |>
    dplyr::arrange(.data$`Author / Year`, .data$`Row Ref`)
}

#' Make plain-English Australia recovered-rows audit history tibble (current Auto Verdict only)
#' @param aus_prio_tb Locked `aus_rev_prio$classified_tb`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param aus_def_obj Pre-patch `aus_def` object (expected 83 rows).
#' @return Plain-English audit history tibble (5 recovered rows).
make_aus_change_history_tb <- function(aus_prio_tb, author_year_tb, aus_def_obj = NULL) {
  if (!is.null(aus_def_obj)) {
    def_tb <- if (is.list(aus_def_obj) && "classified_tb" %in% names(aus_def_obj)) {
      aus_def_obj[["classified_tb"]]
    } else {
      aus_def_obj
    }
    rec_tb <- dplyr::anti_join(transform_row_key_tb(aus_prio_tb), transform_row_key_tb(def_tb), by = c(".k", ".kd"))
  } else {
    rec_tb <- aus_prio_tb |>
      dplyr::filter(
        (as.character(.data$Paper_id) == "435" & as.character(.data$.summary_row_id) == "20") |
          (as.character(.data$Paper_id) == "549" & .data$Perspective == "Healthcare" &
             as.character(.data$.summary_row_id) %in% c("31", "34", "39", "41") &
             .data$Outcome_Measure == "QALY" & .data$Statistic_Type == "ICER")
      )
  }
  if (nrow(rec_tb) == 0L) return(dplyr::tibble())
  rec_qa <- add_official_ce_qa_tb(rec_tb, is_intl_1L = FALSE)
  sr_v <- get_safe_col_chr(rec_qa, ".summary_row_id")
  ro_v <- get_safe_col_chr(rec_qa, ".src_row_ord")

  dplyr::tibble(
    `Change Type`       = "Recovered Row",
    Study_ID            = as.character(rec_qa[["Paper_id"]]),
    `Row Ref`           = ifelse(!is.na(ro_v), paste0("S", sr_v, " / #", ro_v), paste0("S", sr_v)),
    `Intervention`      = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Final_Intervention")), "Not stated"),
    `Perspective`       = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Perspective")), "Unspecified"),
    `Time Horizon`      = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Time_Horizon")), "Not stated"),
    `Outcome`           = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Outcome_Measure")), "Not stated"),
    `Extracted Result`  = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Final_Result_Text")), "(blank)"),
    `Reviewer Verdict`  = transform_verdict_label_chr(get_safe_col_chr(rec_qa, "CE_Code_Reviewer")),
    `Auto Verdict`      = transform_verdict_label_chr(rec_qa[["CE_Algo_Fixed"]], short_lgl = TRUE),
    `Assessment Tier`   = rec_qa[["CE_Match_Tier"]],
    `Plain Explanation` = "Previously dropped by an overly strict cross-check rule; reinstated after confirming source values (see Tab 4 for the specific row-level Master vs. Extended note)."
  ) |>
    dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
    dplyr::select(
      "Change Type", `Author / Year` = "Author_Year", `Study ID` = "Study_ID",
      "Row Ref", "Intervention", "Perspective", "Time Horizon", "Outcome",
      "Extracted Result", "Reviewer Verdict", "Auto Verdict", "Assessment Tier", "Plain Explanation"
    ) |>
    dplyr::arrange(.data$`Author / Year`, .data$`Row Ref`)
}

#' Make one-row-per-study index table for Tab 7 (Author / Year first)
#' @param base_tb Clean reviewer base tibble.
#' @param issues_tb Priority issues tibble.
#' @return Study-level index tibble sorted by highest review need, then Author / Year.
make_study_index_tb <- function(base_tb, issues_tb) {
  manual_ids <- issues_tb |>
    dplyr::filter(.data$`Flag Source` == "Logged Review Note") |>
    dplyr::pull("Study ID") |>
    unique()

  idx_ord <- c("High - Missing Index", "Medium - Projected Index", "Medium - Empirical Spread", "Low - Fallback Index", "OK - Official Observed")

  base_tb |>
    dplyr::group_by(.data$Author_Year, .data$Study_ID) |>
    dplyr::summarise(
      `Comparisons`          = dplyr::n(),
      `Perspectives`         = paste(sort(unique(.data$Perspective)), collapse = ", "),
      `Currency (Src)`       = paste(sort(unique(.data$Source_Currency)), collapse = ", "),
      `Index Status`         = dplyr::first(.data$Index_Status),
      `Master/Ext. Mismatch` = sum(.data$Row_Check_Status %in% c("High - Master/Ext. Mismatch", "Medium - Source Diff")),
      `Exact Match`          = sum(.data$CE_Match_Tier == "Exact Match (Tables A-D)"),
      `No-CI Band`           = sum(.data$CE_Match_Tier == "Within no-CI band (verify paper)"),
      `Disagreements`        = sum(.data$CE_Match_Tier == "Disagreement (check source)"),
      `Missing Unit/Tab C`   = sum(.data$CE_Match_Tier %in% c("Missing outcome unit (check source)", "Table C: natural unit (reviewer judgement)")),
      `Parser Flags`         = sum(.data$Range_In_CI_lgl | .data$Prob_Missed_lgl),
      `Overlapping (Drop)`   = sum(.data$Kept_CUA_Rule != "Kept"),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      `Has Manual Note` = ifelse(.data$Study_ID %in% manual_ids, "Yes", "No"),
      .io = match(.data$`Index Status`, idx_ord)
    ) |>
    dplyr::rename(`Author / Year` = "Author_Year", `Study ID` = "Study_ID") |>
    dplyr::arrange(
      dplyr::desc(.data$`Has Manual Note` == "Yes"),
      dplyr::desc(.data$`Master/Ext. Mismatch`),
      .data$.io,
      dplyr::desc(.data$`Parser Flags`),
      dplyr::desc(.data$`Disagreements`),
      .data$`Author / Year`
    ) |>
    dplyr::select(-".io")
}

#' Make clean reviewer-facing Full Dataset table for Tab 8 (Author / Year first)
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `In Priority View` filter column.
#' @return Plain-English full dataset tibble.
make_full_reference_tb <- function(base_tb, show_priority_col_lgl = FALSE) {
  out_tb <- dplyr::tibble(
    `Author / Year`          = base_tb[["Author_Year"]],
    `Study ID`               = base_tb[["Study_ID"]],
    `Row Ref`                = base_tb[["Ref_Code"]],
    `Perspective`            = base_tb[["Perspective"]],
    `Time Horizon`           = base_tb[["Time_Horizon"]],
    `Intervention`           = base_tb[["Intervention"]],
    `Comparator`             = base_tb[["Comparator"]],
    `Outcome`                = base_tb[["Outcome_Measure"]],
    `Statistic`              = base_tb[["Statistic_Type"]],
    `Currency (Src)`         = base_tb[["Source_Currency"]],
    `EE Type`                = base_tb[["EE_Type"]],
    `Extracted Result`       = base_tb[["Extracted_Result"]],
    `Reviewer Verdict`       = base_tb[["Reviewer_Verdict"]],
    `Auto Verdict`           = base_tb[["Auto_Verdict_Short"]],
    `Assessment Tier`        = base_tb[["CE_Match_Tier"]],
    `QA Detail (Tables A-D)` = base_tb[["CE_QA_Detail"]],
    `Parser Flag`            = base_tb[["Parser_Flag"]],
    `Master/Ext. Check`      = base_tb[["Row_Check_Status"]],
    `Index Status`           = base_tb[["Index_Status"]],
    `CUA Rule Status`        = base_tb[["Kept_CUA_Rule"]],
    `Inferred CUA`           = ifelse(base_tb[["Inferred_CUA_lgl"]], "Yes", "No")
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `In Priority View` = base_tb[["In_Priority_View"]], .after = "Perspective")
  }
  out_tb
}

# ---- Make: HTML Visual Components ----

#' Make HTML KPI summary cards block
#' @param cards_ls List of lists, each with `label`, `value`, `sub`, and `accent`.
#' @return `knitr::asis_output` HTML block.
make_kpi_cards_html <- function(cards_ls) {
  card_divs <- vapply(cards_ls, function(c1) {
    sprintf(
      "<div class='kpi-card' style='border-top: 4px solid %s;'><div class='kpi-lbl'>%s</div><div class='kpi-val'>%s</div><div class='kpi-sub'>%s</div></div>",
      c1$accent,
      htmltools::htmlEscape(c1$label),
      htmltools::htmlEscape(c1$value),
      htmltools::htmlEscape(c1$sub)
    )
  }, character(1L))
  knitr::asis_output(paste0("<div class='kpi-grid'>", paste(card_divs, collapse = ""), "</div>"))
}

#' Make clickable "Start Here" navigation strip jumping straight to key tabs
#' @param actions_ls List of lists, each with `title`, `count`, `desc`, and `tab_prefix`.
#' @return `knitr::asis_output` HTML block.
make_action_cards_html <- function(actions_ls) {
  btns <- vapply(actions_ls, function(a1) {
    sprintf(
      "<button type='button' class='act-card' onclick=\"goTab('%s');\"><div class='act-top'><span class='act-title'>%s</span><span class='act-cnt'>%s</span></div><div class='act-desc'>%s</div></button>",
      htmltools::htmlEscape(a1$tab_prefix),
      htmltools::htmlEscape(a1$title),
      htmltools::htmlEscape(a1$count),
      htmltools::htmlEscape(a1$desc)
    )
  }, character(1L))
  knitr::asis_output(paste0("<div class='act-lbl'>Start here — jump directly to a review queue:</div><div class='act-grid'>", paste(btns, collapse = ""), "</div>"))
}

#' Make HTML heatmap table for Reviewer x Auto Verdict confusion matrix
#' @param cm_ls List returned by `calculate_confusion_mat_ls()`.
#' @param heading_1L_chr Plain title above matrix.
#' @return `knitr::asis_output` HTML block.
make_confusion_heatmap_html <- function(cm_ls, heading_1L_chr) {
  mat <- cm_ls$mat
  r_lvls <- cm_ls$rows
  c_lvls <- cm_ls$cols
  row_tots <- rowSums(mat)
  col_tots <- colSums(mat)
  grand_tot <- sum(mat)

  th_cells <- paste0(
    "<th>Reviewer \\ Auto Verdict</th>",
    paste(sprintf("<th>%s</th>", htmltools::htmlEscape(c_lvls)), collapse = ""),
    "<th>Row Total</th>"
  )

  body_rows <- vapply(seq_along(r_lvls), function(i) {
    rl <- r_lvls[i]
    rt <- row_tots[i]
    tds <- vapply(seq_along(c_lvls), function(j) {
      cl <- c_lvls[j]
      val <- mat[i, j]
      pct <- if (rt > 0) 100 * val / rt else 0
      is_neutral <- cl %in% c("Unscored / NA", "ROI > 1 (Check CM)", "Check w/ Cathy") || rl == "Unscored / NA"
      bg <- if (val == 0L) {
        "#f8fafc"
      } else if (is_neutral) {
        "#e2e8f0"
      } else if (rl == cl) {
        sprintf("rgba(22, 163, 74, %.2f)", round(0.18 + 0.62 * (pct / 100), 2))
      } else {
        sprintf("rgba(234, 88, 12, %.2f)", round(0.10 + 0.55 * (pct / 100), 2))
      }
      fg <- if (val > 0L && pct > 55 && !is_neutral) "#ffffff" else "#1e293b"
      tip <- htmltools::htmlEscape(
        sprintf("Reviewer: %s | Auto Verdict: %s — %d comparisons (%.1f%% of Reviewer %s)", rl, cl, val, pct, rl)
      )
      sprintf(
        "<td class='cm-cell' style='background:%s;color:%s;' title='%s'><strong>%s</strong><span class='cm-pct'>%.0f%%</span></td>",
        bg, fg, tip, format(val, big.mark = ","), pct
      )
    }, character(1L))
    paste0(
      "<tr><th class='cm-row-hdr'>", htmltools::htmlEscape(rl), "</th>",
      paste(tds, collapse = ""),
      "<td class='cm-tot'><strong>", format(rt, big.mark = ","), "</strong></td></tr>"
    )
  }, character(1L))

  foot_cells <- paste0(
    "<th class='cm-row-hdr'>Column Total</th>",
    paste(sprintf("<td class='cm-tot'><strong>%s</strong></td>", format(col_tots, big.mark = ",")), collapse = ""),
    "<td class='cm-tot'><strong>", format(grand_tot, big.mark = ","), "</strong></td>"
  )

  html_1L <- paste0(
    "<div class='cm-wrap'><div class='cm-title'>", htmltools::htmlEscape(heading_1L_chr), "</div>",
    "<table class='cm-table'><thead><tr>", th_cells, "</tr></thead><tbody>",
    paste(body_rows, collapse = ""), "</tbody><tfoot><tr>", foot_cells, "</tr></tfoot></table>",
    "<div class='cm-legend'><span class='leg-box' style='background:rgba(22,163,74,0.55)'></span> Exact match &nbsp;&nbsp; ",
    "<span class='leg-box' style='background:rgba(234,88,12,0.45)'></span> Differs (many are missing-CI Uncertain — see Tab 3) &nbsp;&nbsp; ",
    "<span class='leg-box' style='background:#e2e8f0'></span> Manual judgement / Unscored &nbsp;&nbsp; (% = share of Reviewer row)</div></div>"
  )
  knitr::asis_output(html_1L)
}

#' Make a clean, searchable DT table configured for non-technical reviewers
#' @param tb Data frame or tibble.
#' @param file_stem_1L_chr Export filename stem for CSV/Excel buttons.
#' @param page_len_1L_int Rows per page.
#' @param filter_cols_chr Columns converted to dropdown factor filters.
#' @param wrap_cols_chr Columns given medium text wrapping.
#' @param wide_cols_chr Columns given wide text wrapping.
#' @param extract_cols_chr Multi-block raw extract columns formatted with `white-space: pre-line`.
#' @return `DT::datatable` widget or empty-state HTML block.
make_reviewer_dt <- function(tb,
                             file_stem_1L_chr = "validation_export",
                             page_len_1L_int  = 15L,
                             filter_cols_chr  = c("Priority", "Issue Type", "Flag Source", "Assessment Tier",
                                                  "Reviewer Verdict", "Auto Verdict", "Parser Flag",
                                                  "Check Status", "Index Status", "Master/Ext. Check",
                                                  "Health Index", "General Index", "Fallback Used",
                                                  "Empirical Safe", "Match Method", "Perspective",
                                                  "In Priority View", "EE Type", "Status", "CUA Rule Status",
                                                  "Inferred CUA", "Has Manual Note", "Change Type",
                                                  "Previous Verdict", "Updated Verdict", "Currency (Src)",
                                                  "Currency / Yr", "Outcome"),
                             wrap_cols_chr    = c("Extracted Result", "Intervention", "Comparator",
                                                  "Kept Result in Same Comparison", "Plain Explanation",
                                                  "QA Detail (Tables A-D)", "Index Summary"),
                             wide_cols_chr    = c("What We Noticed", "Suggested Action"),
                             extract_cols_chr = c("Original Summary Extract", "Original Extract")) {
  if (is.null(tb) || nrow(tb) == 0L) {
    return(knitr::asis_output("<div class='callout'><em>No records fall into this category for this cohort.</em></div>"))
  }
  df <- as.data.frame(tb, stringsAsFactors = FALSE, check.names = FALSE)
  for (cn in intersect(filter_cols_chr, names(df))) {
    df[[cn]] <- as.factor(df[[cn]])
  }

  col_defs <- list()
  wrap_idx <- which(names(df) %in% wrap_cols_chr) - 1L
  wide_idx <- which(names(df) %in% wide_cols_chr) - 1L
  ext_idx  <- which(names(df) %in% extract_cols_chr) - 1L
  if (length(wrap_idx) > 0L) col_defs[[length(col_defs) + 1L]] <- list(className = "wrap-col",    targets = as.list(wrap_idx))
  if (length(wide_idx) > 0L) col_defs[[length(col_defs) + 1L]] <- list(className = "wrap-wide",   targets = as.list(wide_idx))
  if (length(ext_idx)  > 0L) col_defs[[length(col_defs) + 1L]] <- list(className = "extract-col", targets = as.list(ext_idx))

  w <- DT::datatable(
    df,
    rownames   = FALSE,
    escape     = TRUE,
    filter     = "top",
    extensions = "Buttons",
    class      = "compact stripe hover row-border",
    options    = list(
      stateSave  = FALSE,
      pageLength = page_len_1L_int,
      lengthMenu = c(10L, 15L, 25L, 50L, 100L),
      scrollX    = TRUE,
      autoWidth  = FALSE,
      dom        = "Blfrtip",
      buttons    = list(
        list(extend = "csv",   filename = file_stem_1L_chr, text = "Download CSV"),
        list(extend = "excel", filename = file_stem_1L_chr, text = "Download Excel")
      ),
      columnDefs = col_defs,
      language   = list(search = "Search all columns:")
    )
  )

  if ("Priority" %in% names(df)) {
    w <- DT::formatStyle(
      w, "Priority",
      backgroundColor = DT::styleEqual(c("High - Check Source", "Medium - Review", "Low - Info / Resolved"), c("#fee2e2", "#fef3c7", "#e0f2fe")),
      color           = DT::styleEqual(c("High - Check Source", "Medium - Review", "Low - Info / Resolved"), c("#991b1b", "#92400e", "#075985")),
      fontWeight      = "600"
    )
  }
  for (cc in intersect(c("Check Status", "Master/Ext. Check"), names(df))) {
    w <- DT::formatStyle(
      w, cc,
      backgroundColor = DT::styleEqual(
        c("High - Master/Ext. Mismatch", "Medium - Source Diff", "Low - Approx Cost Index", "OK - Aligned", "OK - No Flags"),
        c("#fee2e2", "#fef3c7", "#e0f2fe", "#dcfce7", "#f8fafc")
      ),
      color = DT::styleEqual(
        c("High - Master/Ext. Mismatch", "Medium - Source Diff", "Low - Approx Cost Index", "OK - Aligned", "OK - No Flags"),
        c("#991b1b", "#92400e", "#075985", "#166534", "#475569")
      ),
      fontWeight = "600"
    )
  }
  if ("Index Status" %in% names(df)) {
    w <- DT::formatStyle(
      w, "Index Status",
      backgroundColor = DT::styleEqual(
        c("High - Missing Index", "Medium - Projected Index", "Medium - Empirical Spread", "Low - Fallback Index", "OK - Official Observed"),
        c("#fee2e2", "#fef3c7", "#fef3c7", "#e0f2fe", "#dcfce7")
      ),
      color = DT::styleEqual(
        c("High - Missing Index", "Medium - Projected Index", "Medium - Empirical Spread", "Low - Fallback Index", "OK - Official Observed"),
        c("#991b1b", "#92400e", "#92400e", "#075985", "#166534")
      ),
      fontWeight = "600"
    )
  }
  if ("Assessment Tier" %in% names(df)) {
    w <- DT::formatStyle(
      w, "Assessment Tier",
      backgroundColor = DT::styleEqual(
        c("Exact Match (Tables A-D)", "Within no-CI band (verify paper)", "Disagreement (check source)",
          "Negative ICER (check quadrant)", "Missing outcome unit (check source)",
          "Table C: natural unit (reviewer judgement)", "Manual judgement requested (Table A ROI > 1)",
          "Unscored (NA / Not reported)"),
        c("#dcfce7", "#e0f2fe", "#fee2e2", "#fecaca", "#fef3c7", "#ede9fe", "#e0e7ff", "#f1f5f9")
      ),
      color = DT::styleEqual(
        c("Exact Match (Tables A-D)", "Within no-CI band (verify paper)", "Disagreement (check source)",
          "Negative ICER (check quadrant)", "Missing outcome unit (check source)",
          "Table C: natural unit (reviewer judgement)", "Manual judgement requested (Table A ROI > 1)",
          "Unscored (NA / Not reported)"),
        c("#166534", "#075985", "#991b1b", "#7f1d1d", "#92400e", "#5b21b6", "#3730a3", "#475569")
      ),
      fontWeight = "600"
    )
  }
  if ("Status" %in% names(df)) {
    w <- DT::formatStyle(
      w, "Status",
      backgroundColor = DT::styleEqual(c("Dropped (CUA kept)", "Kept — Inferred CUA"), c("#ffedd5", "#fef9c3")),
      color           = DT::styleEqual(c("Dropped (CUA kept)", "Kept — Inferred CUA"), c("#9a3412", "#854d0e")),
      fontWeight      = "600"
    )
  }
  if ("Parser Flag" %in% names(df)) {
    w <- DT::formatStyle(
      w, "Parser Flag",
      backgroundColor = DT::styleEqual(
        c("Range stored in CI cols", "Probability text not parsed", "Range in CI; Missed prob"),
        c("#fee2e2", "#fef3c7", "#fecaca")
      ),
      fontWeight = DT::styleEqual(
        c("Range stored in CI cols", "Probability text not parsed", "Range in CI; Missed prob"),
        c("600", "600", "600")
      )
    )
  }
  w
}

#' Make self-contained R Markdown template lines for a reviewer HTML report
#' @param title_1L_chr Report title.
#' @param subtitle_1L_chr Report subtitle.
#' @param generated_1L_chr Timestamp string.
#' @return Character vector of R Markdown lines.
make_reviewer_rmd_chr <- function(title_1L_chr, subtitle_1L_chr, generated_1L_chr) {
  esc_q <- function(s) gsub('"', '\\"', s, fixed = TRUE)
  c(
    "---",
    paste0('title: "', esc_q(title_1L_chr), '"'),
    paste0('subtitle: "', esc_q(subtitle_1L_chr), '"'),
    paste0('date: "Prepared ', esc_q(generated_1L_chr), '"'),
    "output:",
    "  html_document:",
    "    theme: flatly",
    "    self_contained: true",
    "    toc: false",
    "---",
    "",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE)",
    "```",
    "",
    "<style>",
    "body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Arial, sans-serif; color: #1e293b; background: #f8fafc; font-size: 14px; }",
    ".main-container { max-width: 1500px !important; background: #ffffff; padding: 24px 32px 44px 32px; margin: 16px auto; border-radius: 10px; box-shadow: 0 2px 12px rgba(15,23,42,0.06); }",
    "h1.title { color: #0f3d5e; font-weight: 700; margin-bottom: 4px; }",
    "h3.subtitle { color: #475569; font-size: 16px; margin-top: 2px; }",
    "h4.date { color: #64748b; font-size: 13px; margin-bottom: 18px; }",
    ".nav-pills { border-bottom: 2px solid #e2e8f0; padding-bottom: 8px; margin-bottom: 20px; flex-wrap: wrap; }",
    ".nav-pills > li > a { border-radius: 6px; font-weight: 600; color: #334155; padding: 7px 12px; margin-right: 4px; margin-bottom: 4px; font-size: 13px; }",
    ".nav-pills > li.active > a, .nav-pills > li.active > a:hover, .nav-pills > li.active > a:focus { background-color: #0f3d5e; color: #ffffff; }",
    ".kpi-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(185px, 1fr)); gap: 12px; margin: 14px 0 18px 0; }",
    ".kpi-card { background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 8px; padding: 13px 15px; }",
    ".kpi-lbl { font-size: 11px; text-transform: uppercase; letter-spacing: 0.05em; color: #64748b; font-weight: 700; }",
    ".kpi-val { font-size: 24px; font-weight: 700; color: #0f172a; margin: 4px 0 2px 0; }",
    ".kpi-sub { font-size: 12px; color: #475569; }",
    ".act-lbl { font-size: 12.5px; font-weight: 700; color: #0f3d5e; margin: 8px 0 6px 0; text-transform: uppercase; letter-spacing: 0.04em; }",
    ".act-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap: 10px; margin: 0 0 18px 0; }",
    ".act-card { text-align: left; background: #ffffff; border: 1px solid #cbd5e1; border-left: 4px solid #0284c7; border-radius: 6px; padding: 10px 14px; cursor: pointer; transition: background 0.15s, border-color 0.15s; }",
    ".act-card:hover { background: #f0f9ff; border-color: #0284c7; }",
    ".act-top { display: flex; justify-content: space-between; align-items: baseline; margin-bottom: 3px; }",
    ".act-title { font-weight: 700; color: #0f3d5e; font-size: 13px; }",
    ".act-cnt { font-weight: 700; color: #0284c7; font-size: 14px; }",
    ".act-desc { font-size: 12px; color: #475569; }",
    ".callout { border-left: 4px solid #0284c7; background: #f0f9ff; padding: 12px 16px; border-radius: 0 6px 6px 0; margin: 10px 0 16px 0; line-height: 1.5; }",
    ".callout-warn { border-left-color: #d97706; background: #fffbeb; }",
    ".callout strong { color: #0f172a; }",
    ".cm-wrap { margin: 14px 0 20px 0; overflow-x: auto; }",
    ".cm-title { font-weight: 700; color: #0f3d5e; margin-bottom: 8px; font-size: 15px; }",
    ".cm-table { border-collapse: collapse; font-size: 12.5px; min-width: 680px; }",
    ".cm-table th, .cm-table td { border: 1px solid #cbd5e1; padding: 7px 10px; text-align: center; }",
    ".cm-table thead th { background: #0f3d5e; color: #ffffff; font-weight: 600; }",
    ".cm-row-hdr { background: #f1f5f9; color: #0f172a; text-align: left !important; font-weight: 600; white-space: nowrap; }",
    ".cm-cell { min-width: 82px; cursor: help; }",
    ".cm-cell .cm-pct { display: block; font-size: 11px; opacity: 0.9; }",
    ".cm-tot { background: #f1f5f9; color: #0f172a; }",
    ".cm-legend { font-size: 12px; color: #475569; margin-top: 8px; }",
    ".leg-box { display: inline-block; width: 12px; height: 12px; border-radius: 2px; vertical-align: middle; margin-right: 4px; border: 1px solid #cbd5e1; }",
    ".mini-tbl { width: 100%; border-collapse: collapse; margin: 10px 0 18px 0; font-size: 12.5px; }",
    ".mini-tbl th { background: #0f3d5e; color: #ffffff; padding: 7px 10px; text-align: left; }",
    ".mini-tbl td { border-bottom: 1px solid #e2e8f0; padding: 7px 10px; vertical-align: top; }",
    "table.dataTable { font-size: 12.2px; }",
    "table.dataTable td.wrap-col { min-width: 205px; max-width: 340px; white-space: normal !important; word-break: break-word; }",
    "table.dataTable td.wrap-wide { min-width: 270px; max-width: 440px; white-space: normal !important; word-break: break-word; }",
    "table.dataTable td.extract-col { min-width: 310px; max-width: 480px; white-space: pre-line !important; word-break: break-word; line-height: 1.4; font-size: 11.7px; }",
    ".dataTables_wrapper .dt-buttons { margin-bottom: 8px; }",
    ".dt-button { background: #f1f5f9 !important; border: 1px solid #cbd5e1 !important; border-radius: 4px !important; padding: 4px 10px !important; font-size: 12px !important; color: #0f172a !important; }",
    ".glossary-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(290px, 1fr)); gap: 10px; margin-top: 10px; }",
    ".gloss-item { background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 6px; padding: 9px 12px; font-size: 12.5px; }",
    "@media print { .dataTables_filter, .dt-buttons, .dataTables_paginate, .act-grid, .act-lbl { display: none !important; } }",
    "</style>",
    "",
    "<script>",
    "function goTab(prefix) {",
    "  var links = document.querySelectorAll('.nav-pills > li > a');",
    "  for (var i = 0; i < links.length; i++) {",
    "    if (links[i].textContent.trim().indexOf(prefix) === 0) {",
    "      links[i].click();",
    "      window.scrollTo({ top: 0, behavior: 'smooth' });",
    "      break;",
    "    }",
    "  }",
    "}",
    "document.addEventListener('DOMContentLoaded', function() {",
    "  if (window.jQuery) {",
    "    jQuery(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"], a[data-toggle=\"pill\"]', function() {",
    "      if (jQuery.fn && jQuery.fn.dataTable) {",
    "        jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();",
    "      }",
    "    });",
    "  }",
    "});",
    "</script>",
    "",
    "## Input Data Validation & Issue Explorer {.tabset .tabset-pills}",
    "",
    "### 1. Overview",
    "",
    "```{r kpis}",
    "make_kpi_cards_html(report_ls$kpis_ls)",
    "```",
    "",
    "```{r action_cards}",
    "make_action_cards_html(report_ls$actions_ls)",
    "```",
    "",
    "<div class='callout'>",
    "<strong>What this report is for:</strong> Before finalising Report 4, we checked the locked input dataset across three areas: (1) human reviewer CE verdicts vs. the automated <strong>Auto Verdict</strong> (Tables A–D rules using A$64,000–A$96,000 thresholds), (2) currency-index availability and comparison-level Master vs. Extended cross-checks, and (3) duplicate or overlapping metrics. Every table leads with <strong>Author / Year</strong> for easy lookup (with <strong>Study ID</strong> right beside it).",
    "<br><br><strong>Rule note:</strong> `r report_ls$rule_note_1L`",
    "<br><strong>How to use it:</strong> Click a card above or choose a tab. Every table supports <strong>search</strong>, <strong>sorting</strong>, <strong>column dropdown filters</strong>, and <strong>Download CSV / Excel</strong>.",
    "</div>",
    "",
    "#### Dataset Views Compared",
    "",
    "```{r scope_tbl}",
    "knitr::kable(report_ls$scope_tb, format = 'html', table.attr = \"class='mini-tbl'\", align = 'lrrrrrrr')",
    "```",
    "",
    "```{r cm_heat}",
    "make_confusion_heatmap_html(report_ls$cm_ls, report_ls$cm_heading_1L)",
    "```",
    "",
    "```{r cm_heat_extra}",
    "if (!is.null(report_ls$cm_extra_ls)) {",
    "  make_confusion_heatmap_html(report_ls$cm_extra_ls, report_ls$cm_extra_heading_1L)",
    "}",
    "```",
    "",
    "#### Plain-Language Glossary",
    "",
    "<div class='glossary-grid'>",
    "<div class='gloss-item'><strong>Auto Verdict (Tables A–D):</strong> Applies A$64k–A$96k AUD/QALY thresholds, upper-bound CI rules (for Dominant / below A$64k and A$64k–A$96k), lower-bound CI rule (above A$96k), Table C natural-unit routing, and SW-quadrant QALY-loss inversion. <em>Human judgement still governs final reporting.</em></div>",
    "<div class='gloss-item'><strong>Within no-CI band:</strong> When no 95% CI or CE probability was extracted, Table A conservatively assigns <em>Uncertain</em>. When the reviewer checked the paper and entered <em>CE</em> (or <em>Marginally CE</em>), this tier separates plausible alignments from real disagreements.</div>",
    "<div class='gloss-item'><strong>Master vs. Ext. Check (Row-Level):</strong> Cross-checks a specific comparison's Master summary ICER against the Extended sheet's incremental cost and outcome. A mismatch indicates a sign flip or scale difference between sheets — <em>not</em> necessarily a broken currency index.</div>",
    "<div class='gloss-item'><strong>Index Status (Paper-Level):</strong> Checks whether official PPP/CPI series exist for the study's currency and price year. Reporting costs in USD, EUR, or GBP outside the study country is normal and is <em>not</em> flagged.</div>",
    "<div class='gloss-item'><strong>Parser Flags:</strong> Automated extraction warnings for numeric ranges (e.g., 'X to Y') mistakenly stored in 95% CI columns, or probability text mentioned without a parsed probability value.</div>",
    "<div class='gloss-item'><strong>CUA vs. CEA vs. NB / ROI:</strong> CUA uses QALYs/DALYs; CEA uses natural clinical units (always kept). Net Benefit (INMB/NMB) and ROI/BCR are dropped only in the deduplicated sensitivity view when a CUA exists for the exact same comparison.</div>",
    "</div>",
    "",
    "### 2. Priority Issues",
    "",
    "<div class='callout callout-warn'>",
    "<strong>What this page shows:</strong> A one-row-per-study (or per-comparison) triage queue combining manual review notes, comparison-level Master vs. Extended mismatches, paper-level index warnings, parser flags, and opposite CE vs. Not CE verdicts.",
    "<br><strong>How to investigate:</strong> Filter <strong>Priority</strong> to <em>High - Check Source</em> first, read <strong>Extracted Result</strong> next to <strong>Original Summary Extract</strong>, and open the source paper only where the summary leaves ambiguity.",
    "</div>",
    "",
    "```{r priority_tbl}",
    "make_reviewer_dt(report_ls$issues_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_priority_issues'), page_len_1L_int = 15L)",
    "```",
    "",
    "### 3. CE Assessment",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> Compares human reviewer verdicts directly against <strong>Auto Verdict</strong> (Tables A–D). Rows where no CI/probability was extracted and the reviewer sits inside the allowable point-estimate band are separated from true disagreements.",
    "<br><strong>How to investigate:</strong> Start with <strong>Disagreement (check source)</strong> rows (sorted to the top, with opposite <em>CE vs. Not CE</em> flips first). Filter <strong>Assessment Tier</strong> to inspect <em>Negative ICER</em>, <em>Missing outcome unit</em>, or <em>Within no-CI band</em> separately.",
    "</div>",
    "",
    "#### Breakdown by Assessment Tier",
    "",
    "```{r tier_tbl}",
    "knitr::kable(report_ls$tier_sum_tb, format = 'html', table.attr = \"class='mini-tbl'\", align = 'lrrl')",
    "```",
    "",
    "#### Top Remaining Disagreement Patterns",
    "",
    "```{r disagree_summary}",
    "if (nrow(report_ls$disagree_sum_tb) > 0L) {",
    "  knitr::kable(report_ls$disagree_sum_tb, format = 'html', table.attr = \"class='mini-tbl'\", align = 'lrr')",
    "} else {",
    "  knitr::asis_output('<p><em>Zero true disagreements remain.</em></p>')",
    "}",
    "```",
    "",
    "#### Comparison-Level Review Queue (All Non-Exact-Match Rows)",
    "",
    "```{r ce_check_tbl}",
    "make_reviewer_dt(report_ls$ce_check_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_ce_assessment'), page_len_1L_int = 15L)",
    "```",
    "",
    "### 4. Currency & Cross-Checks",
    "",
    "<div class='callout'>",
    "<strong>Two separate checks shown cleanly below:</strong> (A) <strong>Comparison-Level Checks</strong> pinpoints individual rows where Master summary values conflict with Extended incremental cost/outcome or used an approximate cost index — showing the exact figures side-by-side. (B) <strong>Study-Level Index Checks</strong> reports only whether official PPP/CPI series exist for the study's currency and price year (a single row's sign flip does <em>not</em> turn a valid paper index red). Reporting in USD, EUR, or GBP outside the study country is normal and is <strong>not</strong> flagged.",
    "</div>",
    "",
    "#### A. Comparison-Level Checks (Master vs. Extended & Approximate Cost Indices)",
    "",
    "```{r conv_comp}",
    "if (nrow(report_ls$conv_ls$comp_display_tb) > 0L) {",
    "  make_reviewer_dt(report_ls$conv_ls$comp_display_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_comparison_checks'), page_len_1L_int = 15L)",
    "} else {",
    "  knitr::asis_output(\"<div class='callout'><em>No comparison-level Master-vs-Extended audit pairs or approximate cost-index flags exist for this cohort. Study-level PPP/CPI index checks below remain active.</em></div>\")",
    "}",
    "```",
    "",
    "#### B. Study-Level Index Checks (Currency & Price-Year Series)",
    "",
    "```{r conv_papers}",
    "make_reviewer_dt(report_ls$conv_ls$papers_display_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_index_checks'), page_len_1L_int = 15L)",
    "```",
    "",
    "#### C. Cost-Index Processing Flags (Informational Breakdown)",
    "",
    "```{r conv_harm}",
    "if (nrow(report_ls$conv_ls$harm_summary_tb) > 0L) {",
    "  knitr::kable(report_ls$conv_ls$harm_summary_tb, format = 'html', table.attr = \"class='mini-tbl'\", align = 'lrl')",
    "} else {",
    "  knitr::asis_output('<p><em>No row-level cost-harmonisation flags recorded for this cohort.</em></p>')",
    "}",
    "```",
    "",
    "### 5. Overlapping Metrics",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> Studies reporting both a cost-per-QALY result (<strong>CUA</strong>) <em>and</em> a monetary summary (<strong>INMB, NMB, ROI, or BCR</strong>) for the same intervention, comparator, perspective, and time horizon. Keeping both counts the same finding twice in sensitivity views; natural-unit CEA results are always kept.",
    "<br><strong>How to investigate:</strong> For <em>Dropped (CUA kept)</em> rows, confirm the final column genuinely represents the same comparison. For <em>Kept — Inferred CUA</em>, confirm the unlabelled Dominant/Dominated row truly measures QALYs/DALYs.",
    "</div>",
    "",
    "```{r overlap_tbl}",
    "make_reviewer_dt(report_ls$overlap_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_overlapping_metrics'), page_len_1L_int = 20L)",
    "```",
    "",
    "### 6. Audit History",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> `r report_ls$history_intro_1L`",
    "</div>",
    "",
    "```{r history_tbl}",
    "make_reviewer_dt(report_ls$history_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_audit_history'), page_len_1L_int = 20L)",
    "```",
    "",
    "### 7. Study Index",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> One summary row per study, leading with <strong>Author / Year</strong> and sorted so studies with logged notes, Master/Extended mismatches, index issues, parser flags, and disagreements appear first.",
    "</div>",
    "",
    "```{r study_tbl}",
    "make_reviewer_dt(report_ls$study_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_study_index'), page_len_1L_int = 20L)",
    "```",
    "",
    "### 8. Full Dataset",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> Complete locked dataset with plain-English headers and internal code columns removed. Filter <strong>CUA Rule Status</strong> to switch between full baseline and deduplicated views (and, for Australia, <strong>In Priority View</strong> to switch between all perspectives and the priority perspective view).",
    "</div>",
    "",
    "```{r full_tbl}",
    "make_reviewer_dt(report_ls$full_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_full_dataset'), page_len_1L_int = 25L)",
    "```"
  )
}

# ---- Knit ----

#' Knit a reviewer report list into a single self-contained HTML file (staged in tempdir)
#' @param report_ls Named list of tables, KPIs, and copy for one cohort.
#' @param out_dir_1L_chr External output directory path (Shared Drive).
#' @param out_file_1L_chr Output HTML filename.
#' @return Final path to written HTML file.
knit_reviewer_html <- function(report_ls, out_dir_1L_chr, out_file_1L_chr) {
  rmd_file_1L  <- tempfile(pattern = "reviewer_report_", fileext = ".Rmd")
  stage_dir_1L <- tempfile(pattern = "html_stage_")
  dir.create(stage_dir_1L, recursive = TRUE, showWarnings = FALSE)
  on.exit({
    unlink(rmd_file_1L, force = TRUE)
    unlink(stage_dir_1L, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  writeLines(
    enc2utf8(make_reviewer_rmd_chr(report_ls$title_1L, report_ls$subtitle_1L, report_ls$generated_1L)),
    con = rmd_file_1L,
    useBytes = TRUE
  )

  render_env <- new.env(parent = globalenv())
  render_env$report_ls                   <- report_ls
  render_env$make_kpi_cards_html         <- make_kpi_cards_html
  render_env$make_action_cards_html      <- make_action_cards_html
  render_env$make_confusion_heatmap_html <- make_confusion_heatmap_html
  render_env$make_reviewer_dt            <- make_reviewer_dt

  staged_html_1L <- rmarkdown::render(
    input             = rmd_file_1L,
    output_file       = out_file_1L_chr,
    output_dir        = stage_dir_1L,
    intermediates_dir = tempdir(),
    knit_root_dir     = tempdir(),
    envir             = render_env,
    quiet             = TRUE
  )

  final_html_1L <- file.path(out_dir_1L_chr, out_file_1L_chr)
  ok <- file.copy(staged_html_1L, final_html_1L, overwrite = TRUE)
  if (!isTRUE(ok)) {
    stop(sprintf("Failed to copy rendered HTML to %s", final_html_1L), call. = FALSE)
  }
  final_html_1L
}

# ---- Write & Print ----

#' Write standalone reviewer-friendly interactive HTML reports for INTL and AUS
#' @param intl_ls Locked International results list (`intl_fix3`).
#' @param aus_allp_ls Locked Australia all-perspectives results list (`aus_rev_allp`).
#' @param aus_prio_ls Locked Australia priority-perspectives results list (`aus_rev_prio`).
#' @param out_dir_1L_chr External Shared Drive output directory.
#' @param intl_prev_obj Optional previous International baseline (`intl_tb` / `intl_all_persp`).
#' @param aus_def_obj Optional pre-patch Australia baseline (`aus_def`).
#' @param intl_gt_high_not_ce_1L_lgl Logical; default `TRUE` keeps Table D Note 1 active
#'   (International ICERs above A$96,000 scored `Not CE`). Set `FALSE` for sensitivity runs.
#' @return Invisibly returns named list with paths and headline counts.
write_reviewer_html_reports_ls <- function(intl_ls,
                                           aus_allp_ls,
                                           aus_prio_ls,
                                           out_dir_1L_chr,
                                           intl_prev_obj              = NULL,
                                           aus_def_obj                = NULL,
                                           intl_gt_high_not_ce_1L_lgl = TRUE) {
  assert_html_review_deps()
  assert_external_output_dir(out_dir_1L_chr)

  stamp_1L <- format(Sys.time(), "%d %b %Y, %H:%M %Z")
  rule_note_intl <- if (isTRUE(intl_gt_high_not_ce_1L_lgl)) {
    "For International utility ICERs above A$96,000, Auto Verdict scores Not CE regardless of CI or probability (Table D Note 1), matching human reviewers."
  } else {
    "Sensitivity mode active: International utility ICERs above A$96,000 follow Table A probability and lower-bound CI rules."
  }

  ee_args_ls <- list(
    ee_exclusive_chr        = c("CUA", "CBA"),
    ee_priority_chr         = c("CUA", "CBA", "CEA"),
    treat_nb_as_cba_1L_lgl  = TRUE,
    inherit_dom_cua_1L_chr  = "paper",
    dedup_within_cba_1L_lgl = FALSE
  )

  # --- International ---
  intl_src_ctx <- get_source_context_tb(intl_ls)
  intl_ay_tb   <- get_study_author_year_tb(intl_ls$classified_tb, intl_src_ctx)
  intl_conv_ls <- make_currency_conv_ls(intl_ls, intl_ay_tb)
  intl_ee_ls   <- do.call(make_ee_type_filter_ls, c(list(tb = intl_ls$classified_tb), ee_args_ls))
  intl_base_tb <- transform_reviewer_base_tb(
    tagged_tb                  = intl_ee_ls$tagged_tb,
    src_ctx_tb                 = intl_src_ctx,
    author_year_tb             = intl_ay_tb,
    conv_ls                    = intl_conv_ls,
    is_intl_1L                 = TRUE,
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl
  )
  intl_iss_tb  <- make_priority_issues_tb("International", intl_base_tb, intl_conv_ls, intl_ay_tb)
  intl_hist_tb <- make_intl_change_history_tb(intl_ls$classified_tb, intl_ay_tb, intl_prev_obj, intl_gt_high_not_ce_1L_lgl)

  intl_exact_n <- sum(intl_base_tb$CE_Match_Tier == "Exact Match (Tables A-D)")
  intl_band_n  <- sum(intl_base_tb$CE_Match_Tier == "Within no-CI band (verify paper)")
  intl_dis_n   <- sum(intl_base_tb$CE_Match_Tier == "Disagreement (check source)")
  intl_hi_iss  <- sum(intl_iss_tb$Priority == "High - Check Source")
  intl_pflag_n <- sum(intl_base_tb$Range_In_CI_lgl | intl_base_tb$Prob_Missed_lgl)

  intl_report_ls <- list(
    title_1L            = "International Input Data Validation — Reviewer Guide",
    subtitle_1L         = "CE Auto Verdict checks, comparison-level cross-checks, currency indices, and audit trail",
    generated_1L        = stamp_1L,
    file_stem_1L        = "INTL_validation",
    rule_note_1L        = rule_note_intl,
    kpis_ls             = list(
      list(label = "Studies / Comparisons",  value = sprintf("%s / %s", format(dplyr::n_distinct(intl_base_tb$Study_ID), big.mark = ","), format(nrow(intl_base_tb), big.mark = ",")), sub = sprintf("%s kept under CUA rule", format(sum(intl_base_tb$Kept_CUA_Rule == "Kept"), big.mark = ",")), accent = "#0f3d5e"),
      list(label = "Exact + No-CI Band",     value = sprintf("%.1f%%", 100 * (intl_exact_n + intl_band_n) / nrow(intl_base_tb)), sub = sprintf("%d exact + %d within no-CI band", intl_exact_n, intl_band_n), accent = "#0d9488"),
      list(label = "Disagreements",          value = format(intl_dis_n, big.mark = ","), sub = sprintf("%.1f%% of all comparisons", 100 * intl_dis_n / nrow(intl_base_tb)), accent = "#dc2626"),
      list(label = "Master/Ext. Mismatch",   value = sprintf("%d H / %d M", intl_conv_ls$n_row_high, intl_conv_ls$n_row_med), sub = sprintf("Paper indices: %d H / %d M", intl_conv_ls$n_idx_high, intl_conv_ls$n_idx_med), accent = "#d97706"),
      list(label = "Parser Warnings",        value = format(intl_pflag_n, big.mark = ","), sub = sprintf("%d range-in-CI, %d missed prob", sum(intl_base_tb$Range_In_CI_lgl), sum(intl_base_tb$Prob_Missed_lgl)), accent = "#7c3aed"),
      list(label = "Audit History Updates",  value = format(nrow(intl_hist_tb), big.mark = ","), sub = "Verdicts realigned before locking", accent = "#6366f1")
    ),
    actions_ls          = list(
      list(title = "Priority Issues",         count = paste0(intl_hi_iss, " high"),    desc = "Manual notes, hard flips, missing units & parser warnings", tab_prefix = "2."),
      list(title = "CE Assessment",           count = paste0(intl_dis_n, " rows"),     desc = "Disagreements between Reviewer and Auto Verdict",           tab_prefix = "3."),
      list(title = "Currency & Cross-Checks", count = paste0(intl_conv_ls$n_idx_high + intl_conv_ls$n_idx_med, " idx"), desc = "PPP/CPI index checks & comparison cross-checks", tab_prefix = "4."),
      list(title = "Study Index",             count = paste0(dplyr::n_distinct(intl_base_tb$Study_ID), " studies"), desc = "Browse alphabetically or by highest review need", tab_prefix = "7.")
    ),
    scope_tb            = dplyr::bind_rows(
      calculate_scope_row_tb(intl_base_tb, "Full baseline (all comparisons)"),
      calculate_scope_row_tb(dplyr::filter(intl_base_tb, .data$Kept_CUA_Rule == "Kept"), "Deduplicated sensitivity (one CUA kept; CEA retained)")
    ),
    cm_heading_1L       = "Reviewer Verdict vs. Auto Verdict (Tables A–D) — Full Baseline (1,162 rows)",
    cm_ls               = calculate_confusion_mat_ls(intl_base_tb),
    cm_extra_ls         = NULL,
    cm_extra_heading_1L = NULL,
    issues_tb           = intl_iss_tb,
    tier_sum_tb         = calculate_tier_summary_tb(intl_base_tb),
    disagree_sum_tb     = make_disagreement_summary_tb(intl_base_tb),
    ce_check_tb         = make_ce_check_tb(intl_base_tb, show_priority_col_lgl = FALSE),
    conv_ls             = intl_conv_ls,
    overlap_tb          = make_overlap_review_tb(intl_base_tb, show_priority_col_lgl = FALSE),
    history_intro_1L    = if (nrow(intl_hist_tb) > 0L) {
      "The 38 reviewer-verdict realignments made before locking this dataset (across 13 studies), correcting multi-result cells where item numbering restarted. Zero rows were added or deleted."
    } else {
      "No earlier International baseline was supplied to this session. Re-run with `intl_all_persp.rds` loaded to display the row-level change log."
    },
    history_tb          = intl_hist_tb,
    study_tb            = make_study_index_tb(intl_base_tb, intl_iss_tb),
    full_tb             = make_full_reference_tb(intl_base_tb, show_priority_col_lgl = FALSE)
  )

  # --- Australia ---
  aus_src_ctx  <- get_source_context_tb(aus_allp_ls)
  aus_ay_tb    <- get_study_author_year_tb(aus_allp_ls$classified_tb, aus_src_ctx)
  aus_conv_ls  <- make_currency_conv_ls(aus_allp_ls, aus_ay_tb)
  aus_ee_ls    <- do.call(make_ee_type_filter_ls, c(list(tb = aus_allp_ls$classified_tb), ee_args_ls))
  aus_base_tb  <- transform_reviewer_base_tb(
    tagged_tb                  = aus_ee_ls$tagged_tb,
    src_ctx_tb                 = aus_src_ctx,
    author_year_tb             = aus_ay_tb,
    conv_ls                    = aus_conv_ls,
    is_intl_1L                 = FALSE,
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl,
    prio_tb                    = aus_prio_ls$classified_tb
  )
  aus_prio_ee  <- do.call(make_ee_type_filter_ls, c(list(tb = aus_prio_ls$classified_tb), ee_args_ls))
  aus_prio_b   <- transform_reviewer_base_tb(
    tagged_tb                  = aus_prio_ee$tagged_tb,
    src_ctx_tb                 = get_source_context_tb(aus_prio_ls),
    author_year_tb             = aus_ay_tb,
    conv_ls                    = aus_conv_ls,
    is_intl_1L                 = FALSE,
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl
  )
  aus_iss_tb   <- make_priority_issues_tb("Australia", aus_base_tb, aus_conv_ls, aus_ay_tb)
  aus_hist_tb  <- make_aus_change_history_tb(aus_prio_ls$classified_tb, aus_ay_tb, aus_def_obj)

  aus_exact_n  <- sum(aus_base_tb$CE_Match_Tier == "Exact Match (Tables A-D)")
  aus_band_n   <- sum(aus_base_tb$CE_Match_Tier == "Within no-CI band (verify paper)")
  aus_dis_n    <- sum(aus_base_tb$CE_Match_Tier == "Disagreement (check source)")
  aus_hi_iss   <- sum(aus_iss_tb$Priority == "High - Check Source")
  aus_pflag_n  <- sum(aus_base_tb$Range_In_CI_lgl | aus_base_tb$Prob_Missed_lgl)

  aus_report_ls <- list(
    title_1L            = "Australia Input Data Validation — Reviewer Guide",
    subtitle_1L         = "CE Auto Verdict checks, comparison-level Master/Extended cross-checks, recovered rows, and perspectives",
    generated_1L        = stamp_1L,
    file_stem_1L        = "AUS_validation",
    rule_note_1L        = "Australia applies Table A probability and lower-bound CI rules across all ICER thresholds.",
    kpis_ls             = list(
      list(label = "Studies / Comparisons",  value = sprintf("%d / %d (%d)", dplyr::n_distinct(aus_base_tb$Study_ID), nrow(aus_base_tb), nrow(aus_prio_b)), sub = "All-perspectives (priority view in brackets)", accent = "#0f3d5e"),
      list(label = "Exact + No-CI Band",     value = sprintf("%.1f%%", 100 * (aus_exact_n + aus_band_n) / nrow(aus_base_tb)), sub = sprintf("%d exact + %d within no-CI band", aus_exact_n, aus_band_n), accent = "#0d9488"),
      list(label = "Disagreements",          value = format(aus_dis_n, big.mark = ","), sub = sprintf("%.1f%% of all comparisons", 100 * aus_dis_n / nrow(aus_base_tb)), accent = "#dc2626"),
      list(label = "Master/Ext. Mismatch",   value = sprintf("%d H / %d M", aus_conv_ls$n_row_high, aus_conv_ls$n_row_med), sub = sprintf("Paper indices: %d H / %d M", aus_conv_ls$n_idx_high, aus_conv_ls$n_idx_med), accent = "#d97706"),
      list(label = "Parser Warnings",        value = format(aus_pflag_n, big.mark = ","), sub = sprintf("%d range-in-CI, %d missed prob", sum(aus_base_tb$Range_In_CI_lgl), sum(aus_base_tb$Prob_Missed_lgl)), accent = "#7c3aed"),
      list(label = "Recovered Valid Rows",   value = format(nrow(aus_hist_tb), big.mark = ","), sub = "Reinstated into locked dataset", accent = "#16a34a")
    ),
    actions_ls          = list(
      list(title = "Priority Issues",         count = paste0(aus_hi_iss, " high"),    desc = "Citation checks, row mismatches & parser warnings",          tab_prefix = "2."),
      list(title = "CE Assessment",           count = paste0(aus_dis_n, " rows"),     desc = "Disagreements between Reviewer and Auto Verdict",            tab_prefix = "3."),
      list(title = "Currency & Cross-Checks", count = paste0(aus_conv_ls$n_row_high + aus_conv_ls$n_row_med, " row(s)"), desc = "Exact comparison values behind Master/Ext. flags", tab_prefix = "4."),
      list(title = "Study Index",             count = paste0(dplyr::n_distinct(aus_base_tb$Study_ID), " studies"), desc = "Browse alphabetically or by highest review need", tab_prefix = "7.")
    ),
    scope_tb            = dplyr::bind_rows(
      calculate_scope_row_tb(aus_base_tb, "All perspectives — full baseline"),
      calculate_scope_row_tb(aus_prio_b,  "Priority perspective (Healthcare > Payer > Societal) — baseline"),
      calculate_scope_row_tb(dplyr::filter(aus_base_tb, .data$Kept_CUA_Rule == "Kept"), "All perspectives — deduplicated sensitivity (CUA kept)"),
      calculate_scope_row_tb(dplyr::filter(aus_prio_b,  .data$Kept_CUA_Rule == "Kept"), "Priority perspective — deduplicated sensitivity (CUA kept)")
    ),
    cm_heading_1L       = "Reviewer Verdict vs. Auto Verdict (Tables A–D) — All Perspectives (114 rows)",
    cm_ls               = calculate_confusion_mat_ls(aus_base_tb),
    cm_extra_heading_1L = "Reviewer Verdict vs. Auto Verdict (Tables A–D) — Priority Perspective (88 rows)",
    cm_extra_ls         = calculate_confusion_mat_ls(aus_prio_b),
    issues_tb           = aus_iss_tb,
    tier_sum_tb         = calculate_tier_summary_tb(aus_base_tb),
    disagree_sum_tb     = make_disagreement_summary_tb(aus_base_tb),
    ce_check_tb         = make_ce_check_tb(aus_base_tb, show_priority_col_lgl = TRUE),
    conv_ls             = aus_conv_ls,
    overlap_tb          = make_overlap_review_tb(aus_base_tb, show_priority_col_lgl = TRUE),
    history_intro_1L    = "Five valid Healthcare comparisons previously dropped by an overly strict cross-check rule. After confirming the source values are valid, all five were reinstated into the locked Australian dataset.",
    history_tb          = aus_hist_tb,
    study_tb            = make_study_index_tb(aus_base_tb, aus_iss_tb),
    full_tb             = make_full_reference_tb(aus_base_tb, show_priority_col_lgl = TRUE)
  )

  intl_html_1L <- knit_reviewer_html(intl_report_ls, out_dir_1L_chr, "INTL_Input_Validation_Review.html")
  aus_html_1L  <- knit_reviewer_html(aus_report_ls,  out_dir_1L_chr, "AUS_Input_Validation_Review.html")

  invisible(list(
    intl_html_1L = intl_html_1L,
    aus_html_1L  = aus_html_1L,
    intl_dis     = intl_dis_n,
    aus_dis      = aus_dis_n,
    intl_row_mm  = intl_conv_ls$n_row_high + intl_conv_ls$n_row_med,
    aus_row_mm   = aus_conv_ls$n_row_high  + aus_conv_ls$n_row_med,
    intl_issues  = nrow(intl_iss_tb),
    aus_issues   = nrow(aus_iss_tb)
  ))
}

#' Print console confirmation after exporting reviewer HTML reports
#' @param res_ls Return list from `write_reviewer_html_reports_ls()`.
#' @return Invisibly returns `NULL`.
print_html_export_summary <- function(res_ls) {
  cat("\n=== Exported Interactive Reviewer HTML Reports ===\n")
  cat(sprintf("INTL: %s (%.1f MB | %d disagreements | %d row mismatches | %d triage rows)\n",
              res_ls$intl_html_1L, file.size(res_ls$intl_html_1L) / 1e6,
              res_ls$intl_dis, res_ls$intl_row_mm, res_ls$intl_issues))
  cat(sprintf("AUS : %s (%.1f MB | %d disagreements | %d row mismatches | %d triage rows)\n",
              res_ls$aus_html_1L,  file.size(res_ls$aus_html_1L)  / 1e6,
              res_ls$aus_dis,  res_ls$aus_row_mm,  res_ls$aus_issues))
  invisible(NULL)
}

load_or_mem <- function(obj_nm, rds_nm) {
  if (exists(obj_nm, envir = .GlobalEnv) && !is.null(get(obj_nm, envir = .GlobalEnv))) {
    get(obj_nm, envir = .GlobalEnv)
  } else {
    p <- file.path(lock_dir_1L, rds_nm)
    if (file.exists(p)) readRDS(p) else NULL
  }
}

# ---- Run (works in current session OR fresh session using locked_2026_12 RDS cache) ----

devtools::load_all()



html_res_ls <- write_reviewer_html_reports_ls(
  intl_ls                    = load_or_mem("intl_fix3",    "intl_fix3_locked.rds"),
  aus_allp_ls                = load_or_mem("aus_rev_allp", "aus_rev_allp_locked.rds"),
  aus_prio_ls                = load_or_mem("aus_rev_prio", "aus_rev_prio_locked.rds"),
  out_dir_1L_chr             = html_out_1L,
  intl_prev_obj              = load_or_mem("intl_tb",      "intl_all_persp.rds"),
  aus_def_obj                = load_or_mem("aus_def",      "aus_def_locked.rds"),
  intl_gt_high_not_ce_1L_lgl = TRUE
)

print_html_export_summary(html_res_ls)





