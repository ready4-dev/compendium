# Generate standalone, reviewer-friendly interactive HTML validation reports:
#   - INTL_Input_Validation_Review.html
#   - AUS_Input_Validation_Review.html
# Built for reviewers who undertook extraction & human summaries (zero compendium-app knowledge assumed):
#   - Plain-English headers, status badges, and row-specific "Why It Was Flagged" explanations
#   - Comparison (Intervention vs. Comparator), Perspective & Time Horizon front-and-center in every table
#   - Collapsible Original Summary Cell in browser (full clean text preserved in Search & CSV/Excel)
#   - One-click Quick Filter pills + Show/Hide Columns toggle
#   - Separated Comparison-Level (Master vs. Extended) vs. Study-Level (PPP/CPI Index) checks
#   - Author / Year leads every table; one row per study in Priority Issues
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
  z <- gsub("[\r\n]+", " | ", as.character(x))
  z <- stringr::str_squish(z)
  z[!nzchar(z)] <- NA_character_
  z
}

#' Transform multi-block Raw_Sum_CE_2024 extracts into scannable plain text with block breaks
#' @param x Character vector of raw summary cell extracts.
#' @return Plain UTF-8 text preserving newlines between `---` blocks (safe for all letters).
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

#' Transform intervention and comparator into one concise comparison label
#' @param interv_chr Intervention vector.
#' @param comp_chr Comparator vector.
#' @return Character vector formatted as `"Intervention vs. Comparator"`.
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

#' Transform outcome measure and statistic into one concise reviewer label
#' @param outcome_chr Outcome measure vector.
#' @param stat_chr Statistic type vector.
#' @param ee_raw_chr Raw `EE_Type_Detail` vector.
#' @return Plain-English outcome/metric label vector.
transform_outcome_metric_chr <- function(outcome_chr, stat_chr, ee_raw_chr) {
  om <- dplyr::coalesce(transform_clean_text_chr(outcome_chr), "")
  st <- dplyr::coalesce(transform_clean_text_chr(stat_chr), "")
  dplyr::case_when(
    nzchar(om) & nzchar(st) ~ paste0(om, " (", st, ")"),
    nzchar(st)              ~ st,
    nzchar(om)              ~ om,
    ee_raw_chr == "Not_Reported" ~ "Not reported",
    TRUE                    ~ "Unit not stated"
  )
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

#' Transform CE verdict codes into consistent plain labels
#' @param x Character vector of CE verdicts.
#' @param short_lgl Logical; shorten Table A ROI judgement wording for compact displays.
#' @return Plain-English verdict vector.
transform_verdict_label_chr <- function(x, short_lgl = FALSE) {
  z <- stringr::str_squish(as.character(x))
  dplyr::case_when(
    is.na(z) | !nzchar(z) ~ "Not scored / blank",
    short_lgl & grepl("check with cm", z, ignore.case = TRUE)    ~ "ROI > 1 (Judgement call)",
    short_lgl & grepl("check with cathy", z, ignore.case = TRUE) ~ "Check with Cathy",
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

#' Add Tables A-D Auto Verdict and plain-English reviewer explanations
#' @param tb Cohort tibble containing result text, parsed numeric, CI, and probability fields.
#' @param is_intl_1L Logical; `TRUE` for International cohort, `FALSE` for Australia.
#' @param intl_gt_high_not_ce_1L_lgl Logical; when `TRUE` (default), enforces Table D Note 1
#'   (International point estimates above A$96,000 scored `Not CE` regardless of CI/probability).
#' @param t_low_1L Lower WTP threshold in AUD (default `64000`).
#' @param t_high_1L Upper WTP threshold in AUD (default `96000`).
#' @param prob_cut_1L Minimum probability threshold for CE (default `0.60`).
#' @return `tb` with `CE_Algo_Fixed`, `CE_Why_Flagged`, `CE_Review_Status`, `Range_In_CI_lgl`, `Prob_Missed_lgl`.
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

  # Read-warning flags (excluding explicit "probability not reported" and clinical-event probabilities)
  range_in_ci_lgl <- has_ci &
    grepl("\\bto\\b|\\u2013|\\u2014", txt_low) &
    !grepl("95%|\\bci\\b|\\bcri?\\b|cred|confidence|uncertainty", txt_low)
  prob_missed_lgl <- !has_prob &
    grepl("probab|chance", txt_low) &
    !grepl(
      "probabilit(y|ies)\\s*(is|was|were|:)?\\s*(not\\s+reported|nr\\b|unavailable|unknown)|no\\s+probabilit|probabilit(y|ies)\\s+of\\s+(remission|relapse|recovery|response|hospital|suicide|death|dropout)",
      txt_low
    )

  # Auto Verdict (Tables A & C + toggleable Table D Note 1)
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

  # Plain-English uncertainty evidence summary for row explanations
  ci_txt   <- ifelse(has_ci,   paste0("95% CI [", transform_fmt_amt_chr(ce_lo), " to ", transform_fmt_amt_chr(ce_hi), "]"), "")
  prob_txt <- ifelse(has_prob, paste0("CE probability ", round(100 * prob_ce), "%", ifelse(!is.na(prob_wtp), paste0(" at $", transform_fmt_amt_chr(prob_wtp)), "")), "")
  ev_txt   <- dplyr::case_when(
    nzchar(prob_txt) & nzchar(ci_txt) ~ paste0(prob_txt, "; ", ci_txt),
    nzchar(prob_txt)                  ~ prob_txt,
    nzchar(ci_txt)                    ~ ci_txt,
    TRUE                              ~ "no 95% CI or CE probability extracted"
  )

  # Allowable no-CI band (used strictly to separate missing-CI reviews from true disagreements)
  allow_chr <- dplyr::case_when(
    is_not_rep ~ NA_character_,
    is_nb & !is.na(ce_val) & ce_val > 0 & !has_ci & !has_prob ~ "CE; Uncertain",
    is_nb & !is.na(ce_val) & ce_val < 0 & !has_ci & !has_prob ~ "Not CE; Uncertain",
    is_util & (is_dom_pos | (!is.na(ce_val) & ce_val < t_low_1L)) & !has_ci & !has_prob ~ "CE; Uncertain",
    is_util & !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L & !has_ci & !has_prob ~ "Marginally CE; Uncertain",
    TRUE ~ NA_character_
  )
  in_allow <- mapply(function(r, a) {
    if (is.na(r) || is.na(a)) return(FALSE)
    r %in% trimws(strsplit(a, ";", fixed = TRUE)[[1L]])
  }, rev_v, allow_chr, USE.NAMES = FALSE)

  # Plain-English Review Status
  status_chr <- dplyr::case_when(
    is.na(rev_v) | !nzchar(rev_v) | is_not_rep | is.na(off_chr) ~ "Not scored (missing / not reported)",
    is_ratio & off_chr == "Read paper and make judgement call, check with CM if still unsure" ~ "ROI > 1 (judgement call)",
    !is_util & is_nat_text & off_chr == "Uncertain" ~ "Natural-unit result (judgement call)",
    !is_util & !is_nat_text & off_chr == "Uncertain" ~ "Action: Confirm outcome unit",
    is_util & !is_dom_pos & !is_dom_neg & !is_sw & !is.na(ce_val) & ce_val < 0 ~ "Action: Check negative ICER sign",
    rev_v == off_chr ~ "Agreed",
    in_allow ~ "Verify in paper (no CI extracted)",
    TRUE ~ "Action: Check disagreement"
  )

  # Plain-English row-specific explanation (no app jargon)
  why_base <- dplyr::case_when(
    is_not_rep ~ "Result entered as 'Not reported' or has no numeric value.",
    is.na(off_chr) ~ "Insufficient numeric details extracted to apply automated CE rules.",
    status_chr == "Agreed" ~ paste0("Reviewer and rules agree (", off_chr, "; ", ev_txt, ")."),
    is_nb & !has_ci & !has_prob ~ paste0(
      "Net benefit is ", ifelse(ce_val > 0, "positive", "negative"),
      " with no 95% CI extracted (rules default to Uncertain). Confirm in paper whether the CI crosses $0."
    ),
    is_nb ~ paste0("Net benefit with ", ev_txt, " -> rules assign ", off_chr, "."),
    is_ratio & off_chr == "Read paper and make judgement call, check with CM if still unsure" ~
      "ROI / BCR > 1 with no uncertainty interval — protocol asks reviewers to read the paper and make a judgement call.",
    is_ratio ~ paste0("ROI / BCR (", transform_fmt_amt_chr(roi_val), ") with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is_util & is_nat_text ~ "Clinical / natural-unit outcome (not QALY/DALY) and not Dominant/Dominated — protocol marks Uncertain pending reviewer judgement.",
    !is_util & !is_nat_text ~ "Outcome unit (e.g., QALY vs. clinical scale) was not detected in this row — confirm what unit the ICER uses.",
    is_util & !is_dom_pos & !is_dom_neg & !is_sw & !is.na(ce_val) & ce_val < 0 ~
      "Negative ICER without 'Dominant' or 'saving per QALY loss' wording — confirm in paper whether it is cost-saving (better) or dominated (worse).",
    is_sw ~ paste0("Less costly & less effective (south-west quadrant): saving per QALY lost ($", transform_fmt_amt_chr(abs(ce_val)), ") compared against A$64,000 -> ", off_chr, "."),
    is_dom_neg ~ "Dominated (higher cost, worse outcomes) -> rules assign Not CE.",
    is_dom_pos & !has_ci & !has_prob ~ "Dominant / cost-saving, but no 95% CI or probability was extracted (rules default to Uncertain). Confirm uncertainty in paper.",
    is_dom_pos ~ paste0("Dominant / cost-saving with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val < t_low_1L & !has_ci & !has_prob ~
      paste0("Point estimate ($", transform_fmt_amt_chr(ce_val), ") is below A$64,000, but no 95% CI or probability was extracted (rules default to Uncertain). Confirm uncertainty in paper."),
    !is.na(ce_val) & ce_val < t_low_1L ~
      paste0("Point estimate ($", transform_fmt_amt_chr(ce_val), ") is below A$64,000 with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L & !has_ci & !has_prob ~
      paste0("Point estimate ($", transform_fmt_amt_chr(ce_val), ") is between A$64,000 and A$96,000, with no 95% CI/probability extracted -> rules default to Uncertain."),
    !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L ~
      paste0("Point estimate ($", transform_fmt_amt_chr(ce_val), ") is between A$64,000 and A$96,000 with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val > t_high_1L & is_intl_1L & intl_gt_high_not_ce_1L_lgl ~
      paste0("Point estimate ($", transform_fmt_amt_chr(ce_val), ") exceeds A$96,000/QALY -> rules assign Not CE for International studies."),
    !is.na(ce_val) & ce_val > t_high_1L ~
      paste0("Point estimate ($", transform_fmt_amt_chr(ce_val), ") exceeds A$96,000/QALY with ", ev_txt, " -> rules assign ", off_chr, "."),
    TRUE ~ paste0("Rules assign ", off_chr, " (", ev_txt, ").")
  )

  warn_add <- paste0(
    ifelse(range_in_ci_lgl, " [Check: a range ('X to Y') was read as a 95% CI — confirm in paper.]", ""),
    ifelse(prob_missed_lgl, " [Check: summary text mentions a probability that was not picked up automatically.]", "")
  )

  dplyr::mutate(
    tb,
    CE_Algo_Fixed    = off_chr,
    CE_Why_Flagged   = paste0(why_base, warn_add),
    CE_Review_Status = status_chr,
    Range_In_CI_lgl  = range_in_ci_lgl,
    Prob_Missed_lgl  = prob_missed_lgl
  )
}

# ---- Make: Currency Index & Comparison-Level Cross-Checks ----

#' Make separated comparison-level cross-check and study-level index audit bundle
#' @param cohort_ls Locked cohort results list.
#' @param author_year_tb One-row-per-study Author / Year lookup from `get_study_author_year_tb()`.
#' @return Named list with `row_checks_tb`, `paper_index_flags_tb`, `comp_display_tb`,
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
      .ref_code  = ifelse(!is.na(.data$.ro_chr), paste0("Row ", .data$.sr_chr, " (#", .data$.ro_chr, ")"), paste0("Row ", .data$.sr_chr))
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

      if (nrow(cands) > 0L && !is.na(a_imp)) {
        fac_vec   <- dplyr::coalesce(rep(a_off, nrow(cands)), cands$Health_Factor_S3)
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
          chosen_idx <- cands$.row_idx[ok_pos[which.min(diffs[ok_pos])]]
        }
      }
      if (is.na(chosen_idx) && nrow(cands) == 1L) chosen_idx <- cands$.row_idx[1L]

      status_lbl <- dplyr::case_when(
        a_stat == "Implausible_Conversion" ~ "High - Sheet Mismatch",
        a_stat == "Minor_Source_Diff"      ~ "Medium - Minor Diff",
        a_stat == "Aligned_With_Official"  ~ "OK - Aligned",
        TRUE                               ~ "Medium - Check Values"
      )
      plain_rsn <- if (a_stat == "Implausible_Conversion") {
        paste0("Summary sheet and Extended sheet conflict: ", a_rsn, " (check source values — currency index itself may be fine).")
      } else {
        a_rsn
      }

      rec <- dplyr::tibble(
        .row_idx        = chosen_idx,
        Study_ID        = a_pid,
        Aud_Status_Lbl  = status_lbl,
        Aud_Perspective = dplyr::coalesce(as.character(ar[["Perspective"]][1L]), "Unspecified"),
        Aud_Horizon     = dplyr::coalesce(get_safe_col_chr(ar, "Time_Horizon")[1L], "Not stated"),
        Aud_Outcome     = dplyr::coalesce(get_safe_col_chr(ar, "Outcome_Measure")[1L], "Not stated"),
        Aud_Currency    = dplyr::coalesce(get_safe_col_chr(ar, "Source_Currency")[1L], "—"),
        Aud_Implied     = a_imp,
        Aud_Official    = a_off,
        Aud_Rel_Diff    = a_diff,
        Aud_Reason      = plain_rsn
      )

      if (!is.na(chosen_idx)) {
        matched_aud_list[[length(matched_aud_list) + 1L]] <- rec
      } else {
        unmatched_aud_list[[length(unmatched_aud_list) + 1L]] <- rec
      }
    }
  }

  sev_ord <- c("High - Sheet Mismatch", "Medium - Minor Diff", "Medium - Check Values", "Low - Approx Cost Index", "OK - Aligned", "OK - No Flags")
  matched_aud_tb <- if (length(matched_aud_list) > 0L) {
    dplyr::bind_rows(matched_aud_list) |>
      dplyr::mutate(.sev = match(.data$Aud_Status_Lbl, sev_ord)) |>
      dplyr::arrange(.data$.row_idx, .data$.sev) |>
      dplyr::group_by(.data$.row_idx) |>
      dplyr::summarise(
        Aud_Status_Lbl = dplyr::first(.data$Aud_Status_Lbl),
        Aud_Implied    = dplyr::first(.data$Aud_Implied),
        Aud_Official   = dplyr::first(.data$Aud_Official),
        Aud_Rel_Diff   = dplyr::first(.data$Aud_Rel_Diff),
        Aud_Reason     = paste(unique(.data$Aud_Reason), collapse = " | "),
        .groups = "drop"
      )
  } else {
    dplyr::tibble(
      .row_idx = integer(0), Aud_Status_Lbl = character(0),
      Aud_Implied = numeric(0), Aud_Official = numeric(0),
      Aud_Rel_Diff = numeric(0), Aud_Reason = character(0)
    )
  }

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
        !is.na(.data$Aud_Reason) & .data$has_approx_row ~ paste0(.data$Aud_Reason, " | Approximate/general cost index applied."),
        !is.na(.data$Aud_Reason)                        ~ .data$Aud_Reason,
        .data$has_approx_row                            ~ "Approximate, blended, or general GDP/CPI factor applied to cost or CI.",
        TRUE                                            ~ "No comparison-level sheet conflict."
      )
    )

  row_checks_tb <- dplyr::transmute(
    row_joined_tb,
    .k, .kd,
    Row_Check_Status,
    Row_Check_Note
  )

  mismatch_by_id <- row_joined_tb |>
    dplyr::group_by(.data$.pid) |>
    dplyr::summarise(
      n_row_high = sum(.data$Row_Check_Status == "High - Sheet Mismatch"),
      n_row_med  = sum(.data$Row_Check_Status %in% c("Medium - Minor Diff", "Medium - Check Values")),
      .groups = "drop"
    ) |>
    dplyr::rename(Study_ID = ".pid")

  src_ext_df <- get_source_context_tb(cohort_ls)
  comp_sel <- row_joined_tb |>
    dplyr::filter(.data$Row_Check_Status != "OK - No Flags") |>
    dplyr::left_join(dplyr::select(src_ext_df, "Paper_id", ".summary_row_id", "Source_Extract"),
                     by = c(".pid" = "Paper_id", ".sr_chr" = ".summary_row_id"))

  comp_matched_tb <- if (nrow(comp_sel) > 0L) {
    dplyr::transmute(
      comp_sel,
      `Check Status`                             = .data$Row_Check_Status,
      `Author / Year`                            = .data$Author_Year_P3,
      `Study ID`                                 = .data$.pid,
      `Comparison (Intervention vs. Comparator)` = transform_comparison_chr(get_safe_col_chr(comp_sel, "Final_Intervention"), get_safe_col_chr(comp_sel, "Final_Comparator")),
      `Perspective`                              = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(comp_sel, "Perspective")), "Unspecified"),
      `Time Horizon`                             = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(comp_sel, "Time_Horizon")), "Not stated"),
      `Outcome`                                  = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(comp_sel, "Outcome_Measure")), "Not stated"),
      `Summary Sheet Value`                      = transform_fmt_amt_chr(.data$.m_ce),
      `Extended Cost (2024 AUD)`                 = transform_fmt_amt_chr(.data$.i_cost),
      `Extended Outcome`                         = transform_fmt_amt_chr(.data$.i_out),
      `Extended Implied (Src Yr)`                = transform_fmt_amt_chr(.data$ext_imp_src_yr),
      `Implied Ratio`                            = transform_fmt_num_chr(.data$Aud_Implied, 3L),
      `Official Index`                           = transform_fmt_num_chr(dplyr::coalesce(.data$Aud_Official, .data$Health_Factor_S3), 3L),
      `Rel. Diff`                                = ifelse(is.na(.data$Aud_Rel_Diff), "—", sprintf("%.1f%%", 100 * .data$Aud_Rel_Diff)),
      `Plain Explanation`                        = .data$Row_Check_Note,
      `Original Summary Cell`                    = dplyr::coalesce(.data$Source_Extract, "—"),
      `Currency / Yr`                            = trimws(paste(dplyr::coalesce(.data$Source_Currency_P3, "—"), dplyr::coalesce(.data$Source_Price_Year_P3, ""))),
      `Sheet Row`                                = .data$.ref_code
    )
  } else {
    dplyr::tibble()
  }

  unmatched_disp_tb <- if (length(unmatched_aud_list) > 0L) {
    dplyr::bind_rows(unmatched_aud_list) |>
      dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
      dplyr::transmute(
        `Check Status`                             = .data$Aud_Status_Lbl,
        `Author / Year`                            = .data$Author_Year,
        `Study ID`                                 = .data$Study_ID,
        `Comparison (Intervention vs. Comparator)` = "See study rows in Full Dataset",
        `Perspective`                              = .data$Aud_Perspective,
        `Time Horizon`                             = .data$Aud_Horizon,
        `Outcome`                                  = .data$Aud_Outcome,
        `Summary Sheet Value`                      = "—",
        `Extended Cost (2024 AUD)`                 = "—",
        `Extended Outcome`                         = "—",
        `Extended Implied (Src Yr)`                = "—",
        `Implied Ratio`                            = transform_fmt_num_chr(.data$Aud_Implied, 3L),
        `Official Index`                           = transform_fmt_num_chr(.data$Aud_Official, 3L),
        `Rel. Diff`                                = ifelse(is.na(.data$Aud_Rel_Diff), "—", sprintf("%.1f%%", 100 * .data$Aud_Rel_Diff)),
        `Plain Explanation`                        = .data$Aud_Reason,
        `Original Summary Cell`                    = "—",
        `Currency / Yr`                            = .data$Aud_Currency,
        `Sheet Row`                                = "Unmatched"
      )
  } else {
    dplyr::tibble()
  }

  comp_display_tb <- dplyr::bind_rows(comp_matched_tb, unmatched_disp_tb)
  if (nrow(comp_display_tb) > 0L && "Check Status" %in% names(comp_display_tb)) {
    comp_display_tb <- comp_display_tb |>
      dplyr::mutate(.ord = match(.data$`Check Status`, sev_ord)) |>
      dplyr::arrange(.data$.ord, .data$`Author / Year`, .data$`Sheet Row`) |>
      dplyr::select(-".ord")
  }

  # Paper-level index table (strictly currency/price-year index health)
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
        .data$is_missing_idx      ~ "High - Missing Index",
        .data$is_proj_cagr        ~ "Medium - Projected Index",
        .data$is_emp_unsafe       ~ "Medium - Empirical Spread",
        .data$Health_Fallback_lgl ~ "Low - Fallback Index",
        TRUE                      ~ "OK - Official Observed"
      ),
      Index_Summary       = mapply(function(miss, proj, emp, fb, hs) {
        parts <- character(0)
        if (isTRUE(miss)) parts <- c(parts, "Official PPP/CPI index missing for this currency/year")
        if (isTRUE(emp))  parts <- c(parts, "Empirical conversion varies across rows or differs from official health index")
        if (isTRUE(proj)) parts <- c(parts, paste0("1-year projected index used (", hs, ")"))
        if (isTRUE(fb))   parts <- c(parts, "Health-specific index unavailable; alternate/general index used")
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
      `Index Status`     = .data$Index_Status,
      `Author / Year`    = .data$Author_Year,
      `Study ID`         = .data$Study_ID,
      `Comparisons`      = .data$Comparisons,
      `Row Mismatches`   = ifelse(.data$n_row_high + .data$n_row_med > 0L, paste0(.data$n_row_high, " H / ", .data$n_row_med, " M"), "0"),
      `Country`          = .data$Country,
      `Currency (Src)`   = .data$Source_Currency,
      `Price Year`       = .data$Source_Price_Year,
      `Health Index`     = .data$Health_Index_Status,
      `Fallback Used`    = ifelse(.data$Health_Fallback_lgl, "Yes", "No"),
      `Health Factor`    = transform_fmt_num_chr(.data$Health_Factor_S3, 3L),
      `Empirical Factor` = transform_fmt_num_chr(.data$Emp_Factor, 3L),
      `Empirical Spread` = ifelse(is.na(.data$Emp_Rel_Spread), "—", sprintf("%.1f%%", 100 * .data$Emp_Rel_Spread)),
      `Index Summary`    = .data$Index_Summary,
      `Target`           = .data$Target_Curr_Yr,
      `General Index`    = .data$General_Index_Status,
      `Empirical Safe`   = dplyr::case_when(is.na(.data$Emp_Safe_raw) ~ "n/a", .data$Emp_Safe_raw ~ "Yes", TRUE ~ "No")
    )

  paper_index_flags_tb <- dplyr::transmute(paper_idx_tb, Study_ID, Index_Status, Index_Summary)

  raw_h <- get_safe_col_chr(cl_tb, "Harmonisation_Flag")
  toks  <- unlist(strsplit(raw_h[!is.na(raw_h) & nzchar(raw_h)], ";\\s*"))
  harm_summary_tb <- if (length(toks) > 0L) {
    dplyr::tibble(Flag = toks) |>
      dplyr::count(.data$Flag, name = "Rows", sort = TRUE) |>
      dplyr::mutate(
        `Plain Meaning` = dplyr::case_when(
          .data$Flag == "CE_PRESERVED_REVIEWER_CONVERSION"        ~ "Summary AUD CE value kept as entered by reviewers.",
          .data$Flag == "COST_PT_HEALTH_PPP_CPI"                  ~ "Point cost converted using official health PPP/CPI index.",
          .data$Flag == "COST_CI_HEALTH_PPP_CPI"                  ~ "Cost CI converted using official health PPP/CPI index.",
          .data$Flag == "COST_PT_GENERAL_GDP_CPI"                 ~ "Point cost converted using general GDP/CPI rather than health CPI.",
          .data$Flag == "COST_CI_GENERAL_GDP_CPI"                 ~ "Cost CI converted using general GDP/CPI rather than health CPI.",
          .data$Flag == "COST_PT_SOCIETAL_DECOMPOSED_CPI_ONLY"    ~ "Societal cost split and converted using CPI-only components.",
          .data$Flag == "COST_PT_SOCIETAL_DECOMPOSED_PPP_AND_CPI" ~ "Societal cost split and converted using PPP + CPI components.",
          .data$Flag == "SOCIETAL_CI_APPROX_GENERAL_INDEX"        ~ "Societal cost CI converted using an approximate general index.",
          .data$Flag == "SOCIETAL_CI_BLENDED_FACTOR"              ~ "Societal cost CI converted using a blended factor.",
          TRUE                                                    ~ "Automated cost conversion metadata tag."
        )
      )
  } else {
    dplyr::tibble()
  }

  has_cs <- "Check Status" %in% names(comp_display_tb)
  list(
    row_checks_tb        = row_checks_tb,
    paper_index_flags_tb = paper_index_flags_tb,
    comp_display_tb      = comp_display_tb,
    papers_display_tb    = papers_display_tb,
    harm_summary_tb      = harm_summary_tb,
    n_row_high           = if (has_cs) sum(comp_display_tb[["Check Status"]] == "High - Sheet Mismatch") else 0L,
    n_row_med            = if (has_cs) sum(comp_display_tb[["Check Status"]] %in% c("Medium - Minor Diff", "Medium - Check Values")) else 0L,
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
#' @param intl_gt_high_not_ce_1L_lgl Logical; Table D Note 1 toggle.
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
  qa_k    <- transform_row_key_tb(qa_tb)
  sr_chr  <- get_safe_col_chr(qa_tb, ".summary_row_id", NA_character_)
  ro_chr  <- get_safe_col_chr(qa_tb, ".src_row_ord", NA_character_)
  ref_chr <- ifelse(!is.na(ro_chr), paste0("Row ", sr_chr, " (#", ro_chr, ")"), paste0("Row ", sr_chr))

  in_prio_chr <- if (!is.null(prio_tb)) {
    k_prio <- transform_row_key_tb(prio_tb)
    ifelse(paste(qa_k$.k, qa_k$.kd, sep = "###") %in% paste(k_prio$.k, k_prio$.kd, sep = "###"), "Yes", "No")
  } else {
    rep("Yes", nrow(qa_tb))
  }

  interv_v <- dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Intervention")), "Not stated")
  comp_v   <- dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Comparator")),   "Not stated")
  out_v    <- dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Outcome_Measure")),    "Not stated")
  stat_v   <- dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Statistic_Type")),     "Not stated")
  ee_raw_v <- get_safe_col_chr(qa_tb, "EE_Type_Detail")

  out_tb <- dplyr::tibble(
    .k                 = qa_k[[".k"]],
    .kd                = qa_k[[".kd"]],
    Study_ID           = as.character(qa_tb[["Paper_id"]]),
    .summary_row_id    = sr_chr,
    Ref_Code           = ref_chr,
    Perspective        = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Perspective")), "Unspecified"),
    Time_Horizon       = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Time_Horizon")), "Not stated"),
    Intervention       = interv_v,
    Comparator         = comp_v,
    Comparison         = transform_comparison_chr(interv_v, comp_v),
    Outcome_Measure    = out_v,
    Statistic_Type     = stat_v,
    Outcome_Metric     = transform_outcome_metric_chr(get_safe_col_chr(qa_tb, "Outcome_Measure"), get_safe_col_chr(qa_tb, "Statistic_Type"), ee_raw_v),
    Source_Currency    = dplyr::coalesce(get_safe_col_chr(qa_tb, "Source_Currency"), "—"),
    EE_Type            = transform_ee_label_chr(ee_raw_v),
    EE_Detail_Raw      = ee_raw_v,
    Extracted_Result   = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Result_Text")), "(blank)"),
    Reviewer_Verdict   = transform_verdict_label_chr(get_safe_col_chr(qa_tb, "CE_Code_Reviewer")),
    Auto_Verdict       = transform_verdict_label_chr(qa_tb[["CE_Algo_Fixed"]]),
    Auto_Verdict_Short = transform_verdict_label_chr(qa_tb[["CE_Algo_Fixed"]], short_lgl = TRUE),
    CE_Why_Flagged     = qa_tb[["CE_Why_Flagged"]],
    CE_Review_Status   = qa_tb[["CE_Review_Status"]],
    Range_In_CI_lgl    = qa_tb[["Range_In_CI_lgl"]],
    Prob_Missed_lgl    = qa_tb[["Prob_Missed_lgl"]],
    Kept_CUA_Rule      = ifelse(dplyr::coalesce(qa_tb[[".keep_ee_lgl"]], TRUE), "Kept", "Omitted (QALY kept)"),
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
      Row_Check_Note   = dplyr::coalesce(.data$Row_Check_Note, "No comparison-level sheet conflict.")
    )

  stopifnot("Row count changed during reviewer base join" = nrow(out_tb) == nrow(tagged_tb))
  out_tb
}

# ---- Calculate ----

#' Calculate reviewer-facing scope summary row (8 plain-English columns)
#' @param tb Reviewer base tibble subset.
#' @param scope_1L_chr Plain-English description of this dataset view.
#' @return One-row tibble.
calculate_scope_row_tb <- function(tb, scope_1L_chr) {
  n_agree  <- sum(tb[["CE_Review_Status"]] == "Agreed")
  n_noci   <- sum(tb[["CE_Review_Status"]] == "Verify in paper (no CI extracted)")
  n_dis    <- sum(tb[["CE_Review_Status"]] == "Action: Check disagreement")
  n_unit_c <- sum(tb[["CE_Review_Status"]] %in% c("Action: Confirm outcome unit", "Natural-unit result (judgement call)"))
  n_other  <- nrow(tb) - n_agree - n_noci - n_dis - n_unit_c

  dplyr::tibble(
    `Dataset View`           = scope_1L_chr,
    `Studies`                = dplyr::n_distinct(tb[["Study_ID"]]),
    `Comparisons`            = nrow(tb),
    `Agreed`                 = sprintf("%d (%.1f%%)", n_agree, 100 * n_agree / nrow(tb)),
    `Verify (No CI)`         = sprintf("%d (%.1f%%)", n_noci,  100 * n_noci  / nrow(tb)),
    `Disagreements`          = sprintf("%d (%.1f%%)", n_dis,   100 * n_dis   / nrow(tb)),
    `Unit / Natural Outcome` = n_unit_c,
    `ROI / Neg / Unscored`   = n_other
  )
}

#' Calculate Reviewer x Auto Verdict confusion matrix counts
#' @param tb Reviewer base tibble.
#' @return Named list with `rows`, `cols`, and count matrix `mat`.
calculate_confusion_mat_ls <- function(tb) {
  v_ord <- c("CE", "Marginally CE", "Not CE", "Uncertain", "ROI > 1 (Judgement call)", "Check with Cathy", "Not scored / blank")
  r_vals <- tb[["Reviewer_Verdict"]]
  c_vals <- tb[["Auto_Verdict_Short"]]
  r_lvls <- c(intersect(v_ord, unique(r_vals)), setdiff(sort(unique(r_vals)), v_ord))
  c_lvls <- c(intersect(v_ord, unique(c_vals)), setdiff(sort(unique(c_vals)), v_ord))
  tab <- table(factor(r_vals, levels = r_lvls), factor(c_vals, levels = c_lvls))
  list(rows = r_lvls, cols = c_lvls, mat = unclass(tab))
}

#' Calculate plain-English Review Status summary table (Tab 3)
#' @param tb Reviewer base tibble.
#' @return Tibble summarising every `CE_Review_Status`.
calculate_tier_summary_tb <- function(tb) {
  ord_chr <- c(
    "Action: Check disagreement",
    "Action: Check negative ICER sign",
    "Action: Confirm outcome unit",
    "Verify in paper (no CI extracted)",
    "Natural-unit result (judgement call)",
    "ROI > 1 (judgement call)",
    "Agreed",
    "Not scored (missing / not reported)"
  )
  tb |>
    dplyr::count(.data$CE_Review_Status, name = "Comparisons") |>
    dplyr::mutate(
      Share = sprintf("%.1f%%", 100 * .data$Comparisons / nrow(tb)),
      .ord  = match(.data$CE_Review_Status, ord_chr),
      `What Reviewers Should Do` = dplyr::case_when(
        .data$CE_Review_Status == "Action: Check disagreement"           ~ "Highest priority — check the comparison result, uncertainty, and reviewer verdict against the paper.",
        .data$CE_Review_Status == "Action: Check negative ICER sign"     ~ "Confirm whether this negative ICER is cost-saving (Dominant) or worse & costlier (Dominated).",
        .data$CE_Review_Status == "Action: Confirm outcome unit"         ~ "Check the paper to confirm whether the outcome is QALYs/DALYs or a clinical measure.",
        .data$CE_Review_Status == "Verify in paper (no CI extracted)"    ~ "No 95% CI or CE probability was extracted (so rules default to Uncertain), while the reviewer verdict matches the point estimate. Spot-check uncertainty in paper.",
        .data$CE_Review_Status == "Natural-unit result (judgement call)" ~ "Clinical/natural-unit outcome (not QALY/DALY); protocol marks Uncertain unless reviewer applies domain judgement.",
        .data$CE_Review_Status == "ROI > 1 (judgement call)"             ~ "Protocol asks reviewers to read the paper and check with CM if unsure (not an error).",
        .data$CE_Review_Status == "Agreed"                               ~ "No check needed — reviewer verdict and automated rules match.",
        TRUE                                                             ~ "Result was 'Not reported' or missing numeric data."
      )
    ) |>
    dplyr::arrange(.data$.ord) |>
    dplyr::select(`Review Status` = "CE_Review_Status", "Comparisons", "Share", "What Reviewers Should Do")
}

# ---- Make: Content Tables ----

#' Make unified Priority Issues queue (one row per study/comparison, full comparison context)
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
      "High - Check Source", "Missing outcome label", "5380", "Row 320",
      "The original summary lists both cost per QALY and cost per point improved on the RTSHIA scale, but the RTSHIA label was dropped during extraction—making two rows look like duplicate 'Dominant' QALY results.",
      "Confirm the two extra 'Dominant' rows belong to RTSHIA (clinical outcome) rather than QALY.",
      "High - Check Source", "Perspective & outcome check", "5426", "Row 218",
      "Original summary separates 'Partial societal' (Dominant) from 'Societal' ($1.48M / $1.11M), but all four rows read 'Societal'. Also verify why '$ per QALY gained: $1,480,075' carries reviewer verdict 'CE' and clarify CWLY.",
      "Confirm perspective wording, the '$1,480,075' CE verdict in the paper, and whether CWLY is a utility measure.",
      "High - Check Source", "Missing outcome unit", "5541", "Row 200",
      "Summary says 'ICER: Cost-saving; ROI: 1.7' without naming the outcome unit. Both rows were kept safely.",
      "Check the paper to confirm the ICER outcome unit and whether the ROI row represents the same comparison.",
      "High - Check Source", "Missing outcome unit", "5949", "Row 361",
      "Summary lists ICER and INMB values for Healthcare and Societal perspectives without naming the outcome unit.",
      "Check the paper to confirm whether the ICER is cost per QALY.",
      "Medium - Review", "Intervention label check", "6259", "Row 38",
      "Two net-benefit rows compare 'Online CBT vs individual CBT' with truncated intervention names, distinct from 'vs No intervention' QALY rows.",
      "Confirm the intervention labels read clearly before exporting tables.",
      "Low - Info / Resolved", "Currency symbol resolved", "5604", "Row 11",
      "A 'EUR per treatment responder' row is now recognised properly as a clinical-unit cost result.",
      "No action needed—logged for transparency.",
      "Low - Info / Resolved", "'Not reported' placeholder", "5919", "Rows 297-299",
      "Placeholder 'Not reported' ICER row was flagged so it no longer hides genuine net-benefit results in this study.",
      "No action needed—logged for transparency.",
      "Low - Info / Resolved", "'Not reported' placeholder", "6307", "Row 201",
      "Placeholder 'Not reported' ICER row was flagged so it no longer hides genuine ROI results in this study.",
      "No action needed—logged for transparency."
    )
  } else {
    dplyr::tribble(
      ~Priority, ~Issue_Type, ~Study_ID, ~Ref_Code, ~What_We_Noticed, ~Suggested_Action,
      "High - Check Source", "Missing reviewer code (3)", "438", "Row 3",
      "Summary column only assigns codes (1) and (2), leaving '(3) FBT vs AFT: Dominant' without a reviewer verdict code (defaults to 'Uncertain').",
      "Check the original summary cell and confirm the intended verdict for '(3) FBT vs AFT'.",
      "High - Check Source", "Citation mismatch", "449", "Citation",
      ay_note("449"),
      "Verify the preferred Author / Year citation so report tables and references match.",
      "High - Check Source", "Citation mismatch", "554", "Citation",
      ay_note("554"),
      "Verify the preferred Author / Year citation so report tables and references match.",
      "High - Check Source", "Citation mismatch", "660", "Citation",
      ay_note("660"),
      "Verify the preferred Author / Year citation so report tables and references match.",
      "Medium - Review", "Numbering restart on NMB block", "504", "Row 27",
      "Extracted item numbers restart (1, 2, 1, 2). First two ICER rows match codes (1) and (2); two net-benefit rows were conservatively marked 'Uncertain'.",
      "Confirm whether the summary codes apply only to the two ICER rows.",
      "Medium - Review", "Item marker typo: (6) vs (3)", "549", "Row 31",
      "On Trauma service for youths, Healthcare carries item marker '(6)' while Societal carries '(3)'. Both evaluate to 'Not CE', so no verdict changed.",
      "Verify whether '(6)' is a minor numbering typo in the extraction sheet.",
      "Low - Info / Resolved", "Reinstated valid row", "435", "Row 20",
      "One valid Healthcare row was restored to the locked dataset (see 'Fixes Already Made' tab).",
      "No action needed.",
      "Low - Info / Resolved", "Reinstated valid rows", "549", "Rows 31,34,39,41",
      "Four valid Healthcare rows were restored to the locked dataset (see 'Fixes Already Made' tab).",
      "No action needed."
    )
  }

  ctx_lookup <- function(id_1L) {
    sub <- dplyr::filter(base_tb, .data$Study_ID == id_1L)
    ay  <- get_first_nonblank_chr(author_year_tb$Author_Year[author_year_tb$Study_ID == id_1L], paste0("Study ", id_1L))
    if (nrow(sub) == 0L) return(list(ay = ay, comp = "Whole study", persp = "—", hor = "—", ext = "—"))
    exts <- unique(sub$Source_Extract[sub$Source_Extract != "—"])
    list(
      ay    = ay,
      comp  = paste(utils::head(sort(unique(sub$Comparison)), 2L), collapse = "; "),
      persp = paste(sort(unique(sub$Perspective)), collapse = ", "),
      hor   = paste(utils::head(sort(unique(sub$Time_Horizon)), 2L), collapse = ", "),
      ext   = if (length(exts) > 0L) exts[1L] else "—"
    )
  }
  ctx_res <- lapply(manual_tb$Study_ID, ctx_lookup)
  manual_full_tb <- manual_tb |>
    dplyr::mutate(
      Author_Year      = vapply(ctx_res, `[[`, character(1L), "ay"),
      Comparison       = ifelse(.data$Ref_Code == "Citation", "Whole study (citation)", vapply(ctx_res, `[[`, character(1L), "comp")),
      Perspective      = ifelse(.data$Ref_Code == "Citation", "All", vapply(ctx_res, `[[`, character(1L), "persp")),
      Time_Horizon     = ifelse(.data$Ref_Code == "Citation", "All", vapply(ctx_res, `[[`, character(1L), "hor")),
      Extracted_Result = "See study rows / summary cell ->",
      Reviewer_Verdict = "—",
      Auto_Verdict     = "—",
      Source_Extract   = vapply(ctx_res, `[[`, character(1L), "ext"),
      Origin           = "Logged Review Note"
    )

  has_comp_hi_med <- nrow(conv_ls$comp_display_tb) > 0L && "Check Status" %in% names(conv_ls$comp_display_tb)
  comp_hi_med <- if (has_comp_hi_med) {
    dplyr::filter(conv_ls$comp_display_tb, .data$`Check Status` %in% c("High - Sheet Mismatch", "Medium - Minor Diff", "Medium - Check Values"))
  } else {
    dplyr::tibble()
  }
  comp_issues_tb <- if (nrow(comp_hi_med) > 0L) {
    dplyr::tibble(
      Priority         = ifelse(comp_hi_med$`Check Status` == "High - Sheet Mismatch", "High - Check Source", "Medium - Review"),
      Issue_Type       = ifelse(comp_hi_med$`Check Status` == "High - Sheet Mismatch", "Summary vs. Extended mismatch", "Summary vs. Extended minor diff"),
      Author_Year      = comp_hi_med$`Author / Year`,
      Study_ID         = comp_hi_med$`Study ID`,
      Comparison       = comp_hi_med$`Comparison (Intervention vs. Comparator)`,
      Perspective      = comp_hi_med$Perspective,
      Time_Horizon     = comp_hi_med$`Time Horizon`,
      Extracted_Result = paste0("Summary: ", comp_hi_med$`Summary Sheet Value`, " | Extended implied: ", comp_hi_med$`Extended Implied (Src Yr)`),
      Reviewer_Verdict = "—",
      Auto_Verdict     = "—",
      What_We_Noticed  = comp_hi_med$`Plain Explanation`,
      Suggested_Action = "Check this specific comparison's ICER and incremental cost/outcome in the paper (Summary vs. Extended sheets disagree).",
      Source_Extract   = comp_hi_med$`Original Summary Cell`,
      Ref_Code         = comp_hi_med$`Sheet Row`,
      Origin           = "Summary vs. Extended"
    )
  } else {
    dplyr::tibble()
  }

  idx_flagged <- dplyr::filter(conv_ls$papers_display_tb, .data$`Index Status` != "OK - Official Observed")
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
        idx_flagged$`Index Status` == "Medium - Empirical Spread" ~ "Empirical conversion spread",
        TRUE                                                      ~ "Fallback index used"
      ),
      Author_Year      = idx_flagged$`Author / Year`,
      Study_ID         = idx_flagged$`Study ID`,
      Comparison       = "Whole study (currency/price-year index)",
      Perspective      = paste0(idx_flagged$Country, " (", idx_flagged$`Currency (Src)`, " ", idx_flagged$`Price Year`, ")"),
      Time_Horizon     = "All",
      Extracted_Result = "See Tab 4 (Study-Level Index) ->",
      Reviewer_Verdict = "—",
      Auto_Verdict     = "—",
      What_We_Noticed  = idx_flagged$`Index Summary`,
      Suggested_Action = dplyr::case_when(
        idx_flagged$`Index Status` == "High - Missing Index" ~ "Confirm official PPP/CPI series on Tab 4.",
        grepl("^Medium", idx_flagged$`Index Status`)         ~ "Review projected or empirical index on Tab 4.",
        TRUE                                                 ~ "No urgent action needed; noted for methods transparency."
      ),
      Source_Extract   = "—",
      Ref_Code         = paste0(idx_flagged$Comparisons, " row(s)"),
      Origin           = "Currency Index"
    )
  } else {
    dplyr::tibble()
  }

  dyn_tb <- base_tb |>
    dplyr::mutate(
      .hard_flip = (
        .data$CE_Review_Status == "Action: Check disagreement" &
          ((.data$Reviewer_Verdict == "CE" & .data$Auto_Verdict == "Not CE") |
             (.data$Reviewer_Verdict == "Not CE" & .data$Auto_Verdict == "CE"))
      )
    ) |>
    dplyr::filter(
      .data$Range_In_CI_lgl |
        .data$Prob_Missed_lgl |
        .data$.hard_flip |
        .data$CE_Review_Status %in% c("Action: Check negative ICER sign", "Action: Confirm outcome unit", "Not scored (missing / not reported)") |
        .data$Inferred_CUA_lgl |
        .data$EE_Detail_Raw == "Not_Reported"
    ) |>
    dplyr::mutate(
      Priority = dplyr::case_when(
        .data$Range_In_CI_lgl | .data$Prob_Missed_lgl | .data$.hard_flip |
          .data$CE_Review_Status == "Action: Check negative ICER sign" ~ "High - Check Source",
        .data$CE_Review_Status %in% c("Action: Confirm outcome unit", "Not scored (missing / not reported)") |
          .data$Inferred_CUA_lgl ~ "Medium - Review",
        TRUE ~ "Low - Info / Resolved"
      ),
      Issue_Type = dplyr::case_when(
        .data$Range_In_CI_lgl                                          ~ "Check if range or 95% CI",
        .data$Prob_Missed_lgl                                          ~ "Probability text not auto-read",
        .data$.hard_flip                                               ~ "Opposite verdict (CE vs Not CE)",
        .data$CE_Review_Status == "Action: Check negative ICER sign"   ~ "Negative ICER — confirm sign",
        .data$CE_Review_Status == "Action: Confirm outcome unit"       ~ "Confirm outcome unit",
        .data$Inferred_CUA_lgl                                         ~ "Confirm if QALY / DALY",
        .data$EE_Detail_Raw == "Not_Reported"                          ~ "'Not reported' result",
        TRUE                                                           ~ "Not scored / missing data"
      ),
      What_We_Noticed = dplyr::case_when(
        .data$Range_In_CI_lgl                                          ~ "Text shows a numeric range ('X to Y') without saying '95% CI', yet those numbers were read into the CI fields.",
        .data$Prob_Missed_lgl                                          ~ "Summary text mentions a probability/chance, but it was not picked up automatically into the probability column.",
        .data$.hard_flip                                               ~ "Human reviewer and automated rules gave opposite CE vs. Not CE verdicts.",
        .data$CE_Review_Status == "Action: Check negative ICER sign"   ~ "Negative ICER without 'Dominant' or 'saving per QALY loss' wording — could be cost-saving or dominated.",
        .data$CE_Review_Status == "Action: Confirm outcome unit"       ~ "No QALY/DALY or clinical unit was detected in this row.",
        .data$Inferred_CUA_lgl                                         ~ "Unlabelled Dominant/Dominated result was treated as QALY/DALY because the same study reports QALY results.",
        .data$EE_Detail_Raw == "Not_Reported"                          ~ "Result entered as 'Not reported' in extraction; retained for completeness.",
        TRUE                                                           ~ "Missing numeric estimate or text prevents automated scoring."
      ),
      Suggested_Action = dplyr::case_when(
        .data$Range_In_CI_lgl                                          ~ "Confirm in the paper whether this is a sensitivity range rather than a 95% CI.",
        .data$Prob_Missed_lgl                                          ~ "Expand the Original Summary Cell to read the probability % and confirm the reviewer verdict.",
        .data$.hard_flip                                               ~ "Check the result, uncertainty, and reviewer verdict against the paper.",
        .data$CE_Review_Status == "Action: Check negative ICER sign"   ~ "Check incremental cost and outcome signs in the paper.",
        .data$CE_Review_Status == "Action: Confirm outcome unit"       ~ "Confirm the outcome unit (e.g., QALY vs. clinical score) in the paper.",
        .data$Inferred_CUA_lgl                                         ~ "Confirm this Dominant/Dominated result truly uses QALYs/DALYs.",
        TRUE                                                           ~ "Confirm against original summary cell."
      ),
      Origin = "Auto Check"
    ) |>
    dplyr::select(
      "Priority", "Author_Year", "Study_ID", "Comparison", "Perspective", "Time_Horizon",
      "Issue_Type", "Extracted_Result", "Reviewer_Verdict", Auto_Verdict = "Auto_Verdict_Short",
      "What_We_Noticed", "Suggested_Action", "Source_Extract", "Ref_Code", "Origin"
    )

  prio_ord  <- c("High - Check Source", "Medium - Review", "Low - Info / Resolved")
  orig_ord  <- c("Logged Review Note", "Summary vs. Extended", "Currency Index", "Auto Check")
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
    `Author / Year`                            = "Author_Year",
    `Study ID`                                 = "Study_ID",
    `Comparison (Intervention vs. Comparator)` = "Comparison",
    `Time Horizon`                             = "Time_Horizon",
    `Issue`                                    = "Issue_Type",
    `Extracted Result`                         = "Extracted_Result",
    `Reviewer Verdict`                         = "Reviewer_Verdict",
    `Auto Verdict`                             = "Auto_Verdict",
    `What We Noticed`                          = "What_We_Noticed",
    `Suggested Action`                         = "Suggested_Action",
    `Original Summary Cell`                    = "Source_Extract",
    `Sheet Row`                                = "Ref_Code",
    `Flag Source`                              = "Origin"
  )
}

#' Make ranked summary of remaining true disagreements for Tab 3
#' @param base_tb Clean reviewer base tibble.
#' @return Summary tibble sorted by descending count.
make_disagreement_summary_tb <- function(base_tb) {
  diff_tb <- dplyr::filter(base_tb, .data$CE_Review_Status == "Action: Check disagreement")
  if (nrow(diff_tb) == 0L) return(dplyr::tibble())
  diff_tb |>
    dplyr::count(
      `Reviewer Verdict` = .data$Reviewer_Verdict,
      `Auto Verdict`     = .data$Auto_Verdict_Short,
      `Metric Type`      = .data$EE_Type,
      name = "Comparisons"
    ) |>
    dplyr::arrange(dplyr::desc(.data$Comparisons)) |>
    dplyr::mutate(`Share of Disagreements` = sprintf("%.1f%%", 100 * .data$Comparisons / sum(.data$Comparisons)))
}

#' Make comparison-level CE review table for Tab 3 (full comparison context up front)
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `Primary Perspective` column (Australia).
#' @return Clean reviewer-facing tibble.
make_ce_check_tb <- function(base_tb, show_priority_col_lgl = FALSE) {
  tier_ord <- c(
    "Action: Check disagreement",
    "Action: Check negative ICER sign",
    "Action: Confirm outcome unit",
    "Verify in paper (no CI extracted)",
    "Natural-unit result (judgement call)",
    "ROI > 1 (judgement call)",
    "Not scored (missing / not reported)"
  )
  df <- base_tb |>
    dplyr::filter(.data$CE_Review_Status != "Agreed") |>
    dplyr::mutate(
      .tord = match(.data$CE_Review_Status, tier_ord),
      .flip = (
        .data$CE_Review_Status == "Action: Check disagreement" &
          ((.data$Reviewer_Verdict == "CE" & .data$Auto_Verdict == "Not CE") |
             (.data$Reviewer_Verdict == "Not CE" & .data$Auto_Verdict == "CE"))
      )
    ) |>
    dplyr::arrange(.data$.tord, dplyr::desc(.data$.flip), .data$Author_Year, .data$Ref_Code)

  out_tb <- dplyr::tibble(
    `Review Status`                            = df[["CE_Review_Status"]],
    `Author / Year`                            = df[["Author_Year"]],
    `Study ID`                                 = df[["Study_ID"]],
    `Comparison (Intervention vs. Comparator)` = df[["Comparison"]],
    `Perspective`                              = df[["Perspective"]],
    `Time Horizon`                             = df[["Time_Horizon"]],
    `Outcome & Metric`                         = df[["Outcome_Metric"]],
    `Extracted Result`                         = df[["Extracted_Result"]],
    `Reviewer Verdict`                         = df[["Reviewer_Verdict"]],
    `Auto Verdict`                             = df[["Auto_Verdict_Short"]],
    `Why It Was Flagged`                       = df[["CE_Why_Flagged"]],
    `Original Summary Cell`                    = df[["Source_Extract"]],
    `Currency (Src)`                           = df[["Source_Currency"]],
    `Summary vs. Ext.`                         = df[["Row_Check_Status"]],
    `Sheet Row`                                = df[["Ref_Code"]]
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `Primary Perspective` = df[["In_Priority_View"]], .after = "Perspective")
  }
  out_tb
}

#' Make Overlapping Metrics table showing omitted rows next to kept QALY comparisons
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `Primary Perspective` column (Australia).
#' @return Clean tibble of omitted and inferred-QALY rows.
make_overlap_review_tb <- function(base_tb, show_priority_col_lgl = FALSE) {
  kept_cua_strict <- base_tb |>
    dplyr::filter(.data$Kept_CUA_Rule == "Kept", .data$EE_Detail_Raw == "CUA") |>
    dplyr::group_by(.data$.key_strict) |>
    dplyr::summarise(
      kept_strict_txt = paste(unique(paste0(.data$Outcome_Metric, ": ", .data$Extracted_Result, " [", .data$Reviewer_Verdict, "]")), collapse = " ;; "),
      .groups = "drop"
    )
  kept_cua_relaxed <- base_tb |>
    dplyr::filter(.data$Kept_CUA_Rule == "Kept", .data$EE_Detail_Raw == "CUA") |>
    dplyr::group_by(.data$.key_relaxed) |>
    dplyr::summarise(
      kept_relaxed_txt = paste(unique(paste0(.data$Outcome_Metric, ": ", .data$Extracted_Result, " [", .data$Reviewer_Verdict, "]")), collapse = " ;; "),
      .groups = "drop"
    )

  ov_tb <- base_tb |>
    dplyr::filter(.data$Kept_CUA_Rule != "Kept" | .data$Inferred_CUA_lgl) |>
    dplyr::left_join(kept_cua_strict,  by = ".key_strict") |>
    dplyr::left_join(kept_cua_relaxed, by = ".key_relaxed") |>
    dplyr::mutate(
      Action_Status = ifelse(.data$Kept_CUA_Rule != "Kept", "Omitted (QALY kept)", "Kept — confirm if QALY/DALY"),
      Kept_Alongside = dplyr::case_when(
        .data$Kept_CUA_Rule == "Kept"  ~ "Kept itself (confirm outcome unit — not stated on this row)",
        !is.na(.data$kept_strict_txt)  ~ .data$kept_strict_txt,
        !is.na(.data$kept_relaxed_txt) ~ paste0("(same study row & horizon) ", .data$kept_relaxed_txt),
        TRUE                           ~ "See study rows in Full Dataset tab"
      )
    ) |>
    dplyr::arrange(.data$Action_Status, .data$Author_Year, .data$Ref_Code)

  out_tb <- dplyr::tibble(
    `Duplicate Action`                         = ov_tb[["Action_Status"]],
    `Author / Year`                            = ov_tb[["Author_Year"]],
    `Study ID`                                 = ov_tb[["Study_ID"]],
    `Comparison (Intervention vs. Comparator)` = ov_tb[["Comparison"]],
    `Perspective`                              = ov_tb[["Perspective"]],
    `Time Horizon`                             = ov_tb[["Time_Horizon"]],
    `Metric Type`                              = ov_tb[["EE_Type"]],
    `Extracted Result`                         = ov_tb[["Extracted_Result"]],
    `Reviewer Verdict`                         = ov_tb[["Reviewer_Verdict"]],
    `Auto Verdict`                             = ov_tb[["Auto_Verdict_Short"]],
    `Kept Result in Same Comparison`           = ov_tb[["Kept_Alongside"]],
    `Sheet Row`                                = ov_tb[["Ref_Code"]]
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `Primary Perspective` = ov_tb[["In_Priority_View"]], .after = "Perspective")
  }
  out_tb
}

#' Make International fixes-already-made table (full comparison context)
#' @param intl_curr_tb Locked `intl_fix3$classified_tb`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param intl_prev_obj Prior baseline list or tibble (`intl_tb` / `intl_all_persp`).
#' @param intl_gt_high_not_ce_1L_lgl Logical; Table D Note 1 toggle.
#' @return Plain-English change log tibble.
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
    c("Paper_id", ".summary_row_id", ".src_row_ord", "Final_Intervention", "Final_Comparator",
      "Perspective", "Time_Horizon", "Final_Result_Text", "CE_Algo_Fixed", "CE_Review_Status"),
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
    `Change Type`                              = "Verdict Realigned",
    Study_ID                                   = as.character(f_tb[["Paper_id"]]),
    `Comparison (Intervention vs. Comparator)` = transform_comparison_chr(get_safe_col_chr(f_tb, "Final_Intervention"), get_safe_col_chr(f_tb, "Final_Comparator")),
    `Perspective`                              = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Perspective")), "Unspecified"),
    `Time Horizon`                             = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Time_Horizon")), "Not stated"),
    `Extracted Result`                         = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Final_Result_Text")), "(blank)"),
    `Previous Verdict`                         = transform_verdict_label_chr(f_tb[["CE_Code_Reviewer_Prev"]]),
    `Updated Verdict`                          = transform_verdict_label_chr(f_tb[["CE_Code_Reviewer_Curr"]]),
    `Auto Verdict`                             = transform_verdict_label_chr(get_safe_col_chr(f_tb, "CE_Algo_Fixed"), short_lgl = TRUE),
    `Review Status`                            = dplyr::coalesce(get_safe_col_chr(f_tb, "CE_Review_Status"), "Not scored (missing / not reported)"),
    `Plain Explanation`                        = "Corrected reviewer-code alignment where item numbering restarted within a multi-result summary cell.",
    `Sheet Row`                                = ifelse(!is.na(ro_v), paste0("Row ", sr_v, " (#", ro_v, ")"), paste0("Row ", sr_v))
  ) |>
    dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
    dplyr::select(
      "Change Type", `Author / Year` = "Author_Year", `Study ID` = "Study_ID",
      "Comparison (Intervention vs. Comparator)", "Perspective", "Time Horizon",
      "Extracted Result", "Previous Verdict", "Updated Verdict", "Auto Verdict",
      "Review Status", "Plain Explanation", "Sheet Row"
    ) |>
    dplyr::arrange(.data$`Author / Year`, .data$`Sheet Row`)
}

#' Make Australia fixes-already-made table (5 recovered rows, full comparison context)
#' @param aus_prio_tb Locked `aus_rev_prio$classified_tb`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param aus_def_obj Pre-patch `aus_def` object.
#' @return Plain-English change log tibble.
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
    `Change Type`                              = "Recovered Row",
    Study_ID                                   = as.character(rec_qa[["Paper_id"]]),
    `Comparison (Intervention vs. Comparator)` = transform_comparison_chr(get_safe_col_chr(rec_qa, "Final_Intervention"), get_safe_col_chr(rec_qa, "Final_Comparator")),
    `Perspective`                              = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Perspective")), "Unspecified"),
    `Time Horizon`                             = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Time_Horizon")), "Not stated"),
    `Outcome`                                  = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Outcome_Measure")), "Not stated"),
    `Extracted Result`                         = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_qa, "Final_Result_Text")), "(blank)"),
    `Reviewer Verdict`                         = transform_verdict_label_chr(get_safe_col_chr(rec_qa, "CE_Code_Reviewer")),
    `Auto Verdict`                             = transform_verdict_label_chr(rec_qa[["CE_Algo_Fixed"]], short_lgl = TRUE),
    `Review Status`                            = rec_qa[["CE_Review_Status"]],
    `Plain Explanation`                        = "Previously dropped by an overly strict cross-check rule; restored into the locked dataset (see Tab 4 for the specific row-level Summary vs. Extended check).",
    `Sheet Row`                                = ifelse(!is.na(ro_v), paste0("Row ", sr_v, " (#", ro_v, ")"), paste0("Row ", sr_v))
  ) |>
    dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
    dplyr::select(
      "Change Type", `Author / Year` = "Author_Year", `Study ID` = "Study_ID",
      "Comparison (Intervention vs. Comparator)", "Perspective", "Time Horizon",
      "Outcome", "Extracted Result", "Reviewer Verdict", "Auto Verdict",
      "Review Status", "Plain Explanation", "Sheet Row"
    ) |>
    dplyr::arrange(.data$`Author / Year`, .data$`Sheet Row`)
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
      `Sheet Mismatches`     = sum(.data$Row_Check_Status %in% c("High - Sheet Mismatch", "Medium - Minor Diff", "Medium - Check Values")),
      `Agreed`               = sum(.data$CE_Review_Status == "Agreed"),
      `Verify (No CI)`       = sum(.data$CE_Review_Status == "Verify in paper (no CI extracted)"),
      `Disagreements`        = sum(.data$CE_Review_Status == "Action: Check disagreement"),
      `Unit / Natural`       = sum(.data$CE_Review_Status %in% c("Action: Confirm outcome unit", "Natural-unit result (judgement call)")),
      `Read Warnings`        = sum(.data$Range_In_CI_lgl | .data$Prob_Missed_lgl),
      `Omitted (QALY Kept)`  = sum(.data$Kept_CUA_Rule != "Kept"),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      `Manual Note` = ifelse(.data$Study_ID %in% manual_ids, "Yes", "No"),
      .io = match(.data$`Index Status`, idx_ord)
    ) |>
    dplyr::rename(`Author / Year` = "Author_Year", `Study ID` = "Study_ID") |>
    dplyr::arrange(
      dplyr::desc(.data$`Manual Note` == "Yes"),
      dplyr::desc(.data$`Sheet Mismatches`),
      .data$.io,
      dplyr::desc(.data$`Read Warnings`),
      dplyr::desc(.data$`Disagreements`),
      .data$`Author / Year`
    ) |>
    dplyr::select(-".io")
}

#' Make clean reviewer-facing Full Dataset table for Tab 8 (Author / Year first)
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `Primary Perspective` filter column.
#' @return Plain-English full dataset tibble.
make_full_reference_tb <- function(base_tb, show_priority_col_lgl = FALSE) {
  out_tb <- dplyr::tibble(
    `Author / Year`         = base_tb[["Author_Year"]],
    `Study ID`              = base_tb[["Study_ID"]],
    `Intervention`          = base_tb[["Intervention"]],
    `Comparator`            = base_tb[["Comparator"]],
    `Perspective`           = base_tb[["Perspective"]],
    `Time Horizon`          = base_tb[["Time_Horizon"]],
    `Outcome & Metric`      = base_tb[["Outcome_Metric"]],
    `Metric Type`           = base_tb[["EE_Type"]],
    `Extracted Result`      = base_tb[["Extracted_Result"]],
    `Reviewer Verdict`      = base_tb[["Reviewer_Verdict"]],
    `Auto Verdict`          = base_tb[["Auto_Verdict_Short"]],
    `Review Status`         = base_tb[["CE_Review_Status"]],
    `Why It Was Flagged`    = base_tb[["CE_Why_Flagged"]],
    `Original Summary Cell` = base_tb[["Source_Extract"]],
    `Currency (Src)`        = base_tb[["Source_Currency"]],
    `Summary vs. Ext.`      = base_tb[["Row_Check_Status"]],
    `Index Status`          = base_tb[["Index_Status"]],
    `Duplicate Check`       = base_tb[["Kept_CUA_Rule"]],
    `Sheet Row`             = base_tb[["Ref_Code"]]
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `Primary Perspective` = base_tb[["In_Priority_View"]], .after = "Perspective")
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
  knitr::asis_output(paste0("<div class='act-lbl'>Jump straight to a review queue:</div><div class='act-grid'>", paste(btns, collapse = ""), "</div>"))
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
      is_neutral <- cl %in% c("Not scored / blank", "ROI > 1 (Judgement call)", "Check with Cathy") || rl == "Not scored / blank"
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
    "<div class='cm-legend'><span class='leg-box' style='background:rgba(22,163,74,0.55)'></span> Agreed &nbsp;&nbsp; ",
    "<span class='leg-box' style='background:rgba(234,88,12,0.45)'></span> Differs (mostly missing-CI rows — see Tab 3) &nbsp;&nbsp; ",
    "<span class='leg-box' style='background:#e2e8f0'></span> Judgement call / Not scored &nbsp;&nbsp; (% = share of Reviewer row)</div></div>"
  )
  knitr::asis_output(html_1L)
}

#' Make a clean, searchable DT table with collapsible Original Summary Cell & Show/Hide Columns
#' @param tb Data frame or tibble.
#' @param file_stem_1L_chr Export filename stem for CSV/Excel buttons.
#' @param page_len_1L_int Rows per page.
#' @param element_id_1L_chr Optional HTML id for binding quick-filter buttons.
#' @param hide_cols_chr Optional vector of secondary column names hidden by default (always exported).
#' @param filter_cols_chr Columns converted to dropdown factor filters.
#' @param wrap_cols_chr Columns given medium text wrapping.
#' @param wide_cols_chr Columns given wide text wrapping.
#' @param extract_cols_chr Raw summary cell columns rendered with expandable `<details>` drawer.
#' @return `DT::datatable` widget or empty-state HTML block.
make_reviewer_dt <- function(tb,
                             file_stem_1L_chr  = "validation_export",
                             page_len_1L_int   = 15L,
                             element_id_1L_chr = NULL,
                             hide_cols_chr     = c("Sheet Row", "Flag Source", "Target", "General Index", "Empirical Safe"),
                             filter_cols_chr   = c("Priority", "Issue", "Flag Source", "Review Status",
                                                   "Reviewer Verdict", "Auto Verdict", "Check Status",
                                                   "Index Status", "Summary vs. Ext.", "Health Index",
                                                   "General Index", "Fallback Used", "Empirical Safe",
                                                   "Perspective", "Primary Perspective", "Metric Type",
                                                   "Duplicate Action", "Duplicate Check", "Manual Note",
                                                   "Change Type", "Previous Verdict", "Updated Verdict",
                                                   "Currency (Src)", "Currency / Yr", "Outcome"),
                             wrap_cols_chr     = c("Comparison (Intervention vs. Comparator)", "Intervention",
                                                   "Comparator", "Extracted Result", "Kept Result in Same Comparison",
                                                   "Plain Explanation", "Index Summary"),
                             wide_cols_chr     = c("Why It Was Flagged", "What We Noticed", "Suggested Action"),
                             extract_cols_chr  = c("Original Summary Cell")) {
  if (is.null(tb) || nrow(tb) == 0L) {
    return(knitr::asis_output("<div class='callout'><em>No records fall into this category for this cohort.</em></div>"))
  }
  df <- as.data.frame(tb, stringsAsFactors = FALSE, check.names = FALSE)
  for (cn in intersect(filter_cols_chr, names(df))) {
    df[[cn]] <- as.factor(df[[cn]])
  }

  ext_r_idx  <- which(names(df) %in% extract_cols_chr)
  escape_arg <- if (length(ext_r_idx) > 0L) setdiff(seq_len(ncol(df)), ext_r_idx) else TRUE

  col_defs <- list()
  wrap_idx <- which(names(df) %in% wrap_cols_chr) - 1L
  wide_idx <- which(names(df) %in% wide_cols_chr) - 1L
  ext_idx  <- ext_r_idx - 1L
  hide_idx <- which(names(df) %in% hide_cols_chr) - 1L

  if (length(wrap_idx) > 0L) col_defs[[length(col_defs) + 1L]] <- list(className = "wrap-col",    targets = as.list(wrap_idx))
  if (length(wide_idx) > 0L) col_defs[[length(col_defs) + 1L]] <- list(className = "wrap-wide",   targets = as.list(wide_idx))
  if (length(hide_idx) > 0L) col_defs[[length(col_defs) + 1L]] <- list(visible = FALSE,           targets = as.list(hide_idx))

  if (length(ext_idx) > 0L) {
    render_ext_js <- DT::JS(paste0(
      "function(data, type, row) {",
      "  if (type !== 'display') { return data; }",
      "  var esc = function(s) {",
      "    return String(s).replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;').replace(/\"/g,'&quot;');",
      "  };",
      "  if (!data || data === '\u2014') { return '\u2014'; }",
      "  var clean = String(data);",
      "  if (clean.length <= 105) { return '<div class=\"src-short\">' + esc(clean) + '</div>'; }",
      "  var prev = clean.replace(/\\s+/g, ' ').slice(0, 92) + '\u2026';",
      "  return '<details class=\"src-details\"><summary>' + esc(prev) + ' <span class=\"src-more\">(expand)</span></summary><div class=\"src-body\">' + esc(clean) + '</div></details>';",
      "}"
    ))
    col_defs[[length(col_defs) + 1L]] <- list(className = "extract-col", render = render_ext_js, targets = as.list(ext_idx))
  }

  btn_list <- list(
    list(extend = "csv",    filename = file_stem_1L_chr, text = "Download CSV",   exportOptions = list(orthogonal = "export")),
    list(extend = "excel",  filename = file_stem_1L_chr, text = "Download Excel", exportOptions = list(orthogonal = "export")),
    list(extend = "colvis", text = "Show / Hide Columns")
  )

  w <- DT::datatable(
    df,
    elementId  = element_id_1L_chr,
    rownames   = FALSE,
    escape     = escape_arg,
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
      buttons    = btn_list,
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
  for (cc in intersect(c("Check Status", "Summary vs. Ext."), names(df))) {
    w <- DT::formatStyle(
      w, cc,
      backgroundColor = DT::styleEqual(
        c("High - Sheet Mismatch", "Medium - Minor Diff", "Medium - Check Values", "Low - Approx Cost Index", "OK - Aligned", "OK - No Flags"),
        c("#fee2e2", "#fef3c7", "#fef3c7", "#e0f2fe", "#dcfce7", "#f8fafc")
      ),
      color = DT::styleEqual(
        c("High - Sheet Mismatch", "Medium - Minor Diff", "Medium - Check Values", "Low - Approx Cost Index", "OK - Aligned", "OK - No Flags"),
        c("#991b1b", "#92400e", "#92400e", "#075985", "#166534", "#475569")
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
  if ("Review Status" %in% names(df)) {
    w <- DT::formatStyle(
      w, "Review Status",
      backgroundColor = DT::styleEqual(
        c("Agreed", "Verify in paper (no CI extracted)", "Action: Check disagreement",
          "Action: Check negative ICER sign", "Action: Confirm outcome unit",
          "Natural-unit result (judgement call)", "ROI > 1 (judgement call)",
          "Not scored (missing / not reported)"),
        c("#dcfce7", "#e0f2fe", "#fee2e2", "#fecaca", "#fef3c7", "#ede9fe", "#e0e7ff", "#f1f5f9")
      ),
      color = DT::styleEqual(
        c("Agreed", "Verify in paper (no CI extracted)", "Action: Check disagreement",
          "Action: Check negative ICER sign", "Action: Confirm outcome unit",
          "Natural-unit result (judgement call)", "ROI > 1 (judgement call)",
          "Not scored (missing / not reported)"),
        c("#166534", "#075985", "#991b1b", "#7f1d1d", "#92400e", "#5b21b6", "#3730a3", "#475569")
      ),
      fontWeight = "600"
    )
  }
  if ("Duplicate Action" %in% names(df)) {
    w <- DT::formatStyle(
      w, "Duplicate Action",
      backgroundColor = DT::styleEqual(c("Omitted (QALY kept)", "Kept — confirm if QALY/DALY"), c("#ffedd5", "#fef9c3")),
      color           = DT::styleEqual(c("Omitted (QALY kept)", "Kept — confirm if QALY/DALY"), c("#9a3412", "#854d0e")),
      fontWeight      = "600"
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
    ".main-container { max-width: 1520px !important; background: #ffffff; padding: 24px 32px 44px 32px; margin: 16px auto; border-radius: 10px; box-shadow: 0 2px 12px rgba(15,23,42,0.06); }",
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
    ".steps-bar { display: grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap: 10px; margin: 12px 0 16px 0; }",
    ".step-box { background: #f8fafc; border: 1px solid #cbd5e1; border-radius: 7px; padding: 10px 14px; font-size: 12.8px; line-height: 1.45; }",
    ".step-num { display: inline-block; background: #0f3d5e; color: #ffffff; border-radius: 999px; width: 20px; height: 20px; text-align: center; font-size: 11px; font-weight: 700; line-height: 20px; margin-right: 6px; }",
    ".act-lbl { font-size: 12px; font-weight: 700; color: #0f3d5e; margin: 10px 0 6px 0; text-transform: uppercase; letter-spacing: 0.04em; }",
    ".act-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap: 10px; margin: 0 0 18px 0; }",
    ".act-card { text-align: left; background: #ffffff; border: 1px solid #cbd5e1; border-left: 4px solid #0284c7; border-radius: 6px; padding: 10px 14px; cursor: pointer; transition: background 0.15s, border-color 0.15s; }",
    ".act-card:hover { background: #f0f9ff; border-color: #0284c7; }",
    ".act-top { display: flex; justify-content: space-between; align-items: baseline; margin-bottom: 3px; }",
    ".act-title { font-weight: 700; color: #0f3d5e; font-size: 13px; }",
    ".act-cnt { font-weight: 700; color: #0284c7; font-size: 14px; }",
    ".act-desc { font-size: 12px; color: #475569; }",
    ".qf-bar { display: flex; flex-wrap: wrap; align-items: center; gap: 6px; margin: 6px 0 12px 0; }",
    ".qf-lbl { font-size: 12px; font-weight: 700; color: #475569; margin-right: 4px; }",
    ".qf-btn { background: #f1f5f9; border: 1px solid #cbd5e1; border-radius: 999px; padding: 4px 12px; font-size: 12px; font-weight: 600; color: #334155; cursor: pointer; }",
    ".qf-btn:hover { background: #e0f2fe; border-color: #0284c7; color: #0f3d5e; }",
    ".qf-btn.qf-active { background: #0f3d5e; border-color: #0f3d5e; color: #ffffff; }",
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
    "table.dataTable { font-size: 12.3px; }",
    "table.dataTable td.wrap-col { min-width: 195px; max-width: 310px; white-space: normal !important; word-break: break-word; }",
    "table.dataTable td.wrap-wide { min-width: 265px; max-width: 420px; white-space: normal !important; word-break: break-word; }",
    "table.dataTable td.extract-col { min-width: 220px; max-width: 380px; white-space: normal !important; word-break: break-word; }",
    ".src-short { white-space: pre-line; font-size: 11.8px; line-height: 1.38; }",
    ".src-details summary { cursor: pointer; font-size: 11.8px; color: #334155; list-style: none; }",
    ".src-details summary::-webkit-details-marker { display: none; }",
    ".src-more { color: #0284c7; font-weight: 600; text-decoration: underline; }",
    ".src-details[open] .src-more { display: none; }",
    ".src-body { margin-top: 6px; padding: 8px 10px; background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 5px; white-space: pre-line; font-size: 11.7px; line-height: 1.42; color: #0f172a; }",
    ".dataTables_wrapper .dt-buttons { margin-bottom: 8px; }",
    ".dt-button { background: #f1f5f9 !important; border: 1px solid #cbd5e1 !important; border-radius: 4px !important; padding: 4px 10px !important; font-size: 12px !important; color: #0f172a !important; }",
    ".glossary-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(290px, 1fr)); gap: 10px; margin-top: 10px; }",
    ".gloss-item { background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 6px; padding: 9px 12px; font-size: 12.5px; }",
    "@media print { .dataTables_filter, .dt-buttons, .dataTables_paginate, .act-grid, .act-lbl, .qf-bar { display: none !important; } }",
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
    "function quickFilter(wrapId, colIdx, pattern, btn) {",
    "  if (!window.jQuery || !jQuery.fn || !jQuery.fn.dataTable) return;",
    "  var $t = jQuery('#' + wrapId + ' table.dataTable');",
    "  if ($t.length === 0) return;",
    "  var api = $t.DataTable();",
    "  api.column(colIdx).search(pattern, true, false).draw();",
    "  if (btn && btn.parentNode) {",
    "    var sibs = btn.parentNode.querySelectorAll('.qf-btn');",
    "    for (var i = 0; i < sibs.length; i++) sibs[i].classList.remove('qf-active');",
    "    btn.classList.add('qf-active');",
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
    "## Input Data Validation & Reviewer Guide {.tabset .tabset-pills}",
    "",
    "### 1. Overview",
    "",
    "```{r kpis}",
    "make_kpi_cards_html(report_ls$kpis_ls)",
    "```",
    "",
    "<div class='steps-bar'>",
    "<div class='step-box'><span class='step-num'>1</span><strong>Start with Tab 2 (Priority Issues):</strong> Check red <em>High - Check Source</em> rows first (citation notes, Summary vs. Extended sheet mismatches, and opposite CE/Not CE verdicts).</div>",
    "<div class='step-box'><span class='step-num'>2</span><strong>Review Tab 3 (CE Assessment):</strong> Click <em>Disagreements Only</em> to inspect genuine verdict differences. Rows labelled <em>Verify in paper (no CI extracted)</em> are lower-priority spot-checks.</div>",
    "<div class='step-box'><span class='step-num'>3</span><strong>Spot-check Tab 4 (Currency &amp; Sheet Checks):</strong> Only inspect rows marked red or amber. Every table can be downloaded directly to Excel for offline comments.</div>",
    "</div>",
    "",
    "```{r action_cards}",
    "make_action_cards_html(report_ls$actions_ls)",
    "```",
    "",
    "<div class='callout'>",
    "<strong>About these checks:</strong> Before finalising Report 4, we cross-checked every extracted comparison against: (1) automated cost-effectiveness rules (<strong>Auto Verdict</strong>, using A$64,000 and A$96,000 AUD/QALY thresholds), (2) currency conversion indices and Summary-vs-Extended sheet consistency, and (3) overlapping QALY and Net Benefit / ROI rows. Every table leads with <strong>Author / Year</strong> and shows the exact <strong>Intervention vs. Comparator</strong>, <strong>Perspective</strong>, and <strong>Time Horizon</strong>.",
    "<br><br><strong>Rule note:</strong> `r report_ls$rule_note_1L`",
    "<br><strong>Reading tips:</strong> Click <strong>(expand)</strong> inside any <em>Original Summary Cell</em> to read the full extracted text without cluttering the table. Use <strong>Show / Hide Columns</strong> to reveal extra reference fields (all columns are always included when you click <strong>Download Excel</strong>).",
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
    "#### Plain-Language Guide",
    "",
    "<div class='glossary-grid'>",
    "<div class='gloss-item'><strong>Auto Verdict:</strong> Applies the project's A$64,000–A$96,000 AUD/QALY thresholds, 95% CI and probability rules, clinical-outcome rules, and south-west quadrant QALY-loss rules. <em>Human reviewer judgement remains the final authority.</em></div>",
    "<div class='gloss-item'><strong>Verify in paper (no CI extracted):</strong> When no 95% CI or probability was extracted from the summary cell, the rules default to <em>Uncertain</em>. If the reviewer checked the paper and coded <em>CE</em> (or <em>Marginally CE</em>), these rows are separated from real disagreements.</div>",
    "<div class='gloss-item'><strong>Summary vs. Extended Check:</strong> Compares a specific row's Summary ICER against the Extended sheet's incremental cost and outcome. A mismatch points to a sign flip or scale difference between sheets — <em>not</em> necessarily a broken currency index.</div>",
    "<div class='gloss-item'><strong>Currency Index Status:</strong> Shows whether official PPP/CPI series exist for the study's currency and price year. Reporting results in USD, EUR, or GBP outside the study country is normal and is <em>not</em> flagged.</div>",
    "<div class='gloss-item'><strong>Overlapping Metrics:</strong> When one comparison reports both a QALY/DALY result and a Net Monetary Benefit or ROI, the deduplicated sensitivity view keeps the QALY/DALY result to avoid double-counting. Clinical-unit (CEA) results are always kept.</div>",
    "<div class='gloss-item'><strong>Fixes Already Made (Tab 6):</strong> Lists earlier alignment fixes already applied before locking this dataset — provided for transparency so reviewers do not need to re-check them.</div>",
    "</div>",
    "",
    "### 2. Priority Issues",
    "",
    "<div class='callout callout-warn'>",
    "<strong>What this page shows:</strong> One row per flagged study or comparison combining logged reviewer notes, Summary-vs-Extended mismatches, currency-index notices, opposite CE/Not CE verdicts, and text-reading warnings.",
    "<br><strong>How to use it:</strong> Click <strong>High Priority Only</strong> below, read <em>Extracted Result</em> alongside <em>What We Noticed</em>, and click <strong>(expand)</strong> on <em>Original Summary Cell</em> whenever you want to inspect the full extraction wording.",
    "</div>",
    "",
    "<div class='qf-bar'>",
    "<span class='qf-lbl'>Quick filter:</span>",
    "<button type='button' class='qf-btn qf-active' onclick=\"quickFilter('dt_issues', 0, '', this);\">All</button>",
    "<button type='button' class='qf-btn' onclick=\"quickFilter('dt_issues', 0, '^High', this);\">High Priority Only</button>",
    "<button type='button' class='qf-btn' onclick=\"quickFilter('dt_issues', 0, '^Medium', this);\">Medium Priority</button>",
    "<button type='button' class='qf-btn' onclick=\"quickFilter('dt_issues', 0, '^Low', this);\">Info / Resolved</button>",
    "</div>",
    "",
    "```{r priority_tbl}",
    "make_reviewer_dt(report_ls$issues_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_priority_issues'), page_len_1L_int = 15L, element_id_1L_chr = 'dt_issues', hide_cols_chr = c('Sheet Row', 'Flag Source'))",
    "```",
    "",
    "### 3. CE Assessment",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> Every comparison where the human <strong>Reviewer Verdict</strong> differs from the automated <strong>Auto Verdict</strong>, showing the exact <strong>Comparison (Intervention vs. Comparator)</strong>, <strong>Perspective</strong>, <strong>Time Horizon</strong>, <strong>Extracted Result</strong>, and a plain-English reason in <strong>Why It Was Flagged</strong>.",
    "<br><strong>How to use it:</strong> Click <strong>Disagreements Only</strong> first (sorted with opposite <em>CE vs. Not CE</em> flips at the top). Rows where the reviewer and rules agree are omitted here to keep the queue focused (all rows remain in Tab 8).",
    "</div>",
    "",
    "#### Summary by Review Status",
    "",
    "```{r tier_tbl}",
    "knitr::kable(report_ls$tier_sum_tb, format = 'html', table.attr = \"class='mini-tbl'\", align = 'lrrl')",
    "```",
    "",
    "#### Breakdown of Disagreements",
    "",
    "```{r disagree_summary}",
    "if (nrow(report_ls$disagree_sum_tb) > 0L) {",
    "  knitr::kable(report_ls$disagree_sum_tb, format = 'html', table.attr = \"class='mini-tbl'\", align = 'lllrr')",
    "} else {",
    "  knitr::asis_output('<p><em>Zero true disagreements remain.</em></p>')",
    "}",
    "```",
    "",
    "#### Comparison-Level Review Queue",
    "",
    "<div class='qf-bar'>",
    "<span class='qf-lbl'>Quick filter:</span>",
    "<button type='button' class='qf-btn qf-active' onclick=\"quickFilter('dt_ce', 0, '', this);\">All Needing Review</button>",
    "<button type='button' class='qf-btn' onclick=\"quickFilter('dt_ce', 0, 'Action: Check disagreement', this);\">Disagreements Only</button>",
    "<button type='button' class='qf-btn' onclick=\"quickFilter('dt_ce', 0, 'Verify in paper', this);\">Missing CI (Spot-Check)</button>",
    "<button type='button' class='qf-btn' onclick=\"quickFilter('dt_ce', 0, 'negative ICER|Confirm outcome unit', this);\">Negative ICER &amp; Missing Unit</button>",
    "<button type='button' class='qf-btn' onclick=\"quickFilter('dt_ce', 0, 'judgement call', this);\">Judgement Calls (CEA / ROI)</button>",
    "</div>",
    "",
    "```{r ce_check_tbl}",
    "make_reviewer_dt(report_ls$ce_check_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_ce_assessment'), page_len_1L_int = 15L, element_id_1L_chr = 'dt_ce', hide_cols_chr = c('Currency (Src)', 'Summary vs. Ext.', 'Sheet Row'))",
    "```",
    "",
    "### 4. Currency & Sheet Checks",
    "",
    "<div class='callout'>",
    "<strong>Two separate checks shown clearly below:</strong> (A) <strong>Comparison-Level Sheet Checks</strong> identifies individual comparisons where the Summary sheet value disagrees with the Extended sheet's incremental cost/outcome — showing the exact intervention, comparator, perspective, and values side-by-side. (B) <strong>Study-Level Index Checks</strong> reports only whether official PPP/CPI series exist for each study's currency and price year (a single row mismatch does <em>not</em> mark a valid study index red).",
    "</div>",
    "",
    "#### A. Comparison-Level Checks (Summary Sheet vs. Extended Sheet)",
    "",
    "```{r conv_comp}",
    "if (nrow(report_ls$conv_ls$comp_display_tb) > 0L) {",
    "  make_reviewer_dt(report_ls$conv_ls$comp_display_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_comparison_checks'), page_len_1L_int = 15L, hide_cols_chr = c('Currency / Yr', 'Sheet Row'))",
    "} else {",
    "  knitr::asis_output(\"<div class='callout'><em>No comparison-level Summary-vs-Extended conflicts or approximate cost-index flags exist for this cohort. Study-level currency index checks below remain active.</em></div>\")",
    "}",
    "```",
    "",
    "#### B. Study-Level Index Checks (Currency & Price-Year Series)",
    "",
    "```{r conv_papers}",
    "make_reviewer_dt(report_ls$conv_ls$papers_display_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_index_checks'), page_len_1L_int = 15L, hide_cols_chr = c('Target', 'General Index', 'Empirical Safe'))",
    "```",
    "",
    "#### C. Cost Conversion Notes (Informational Summary)",
    "",
    "```{r conv_harm}",
    "if (nrow(report_ls$conv_ls$harm_summary_tb) > 0L) {",
    "  knitr::kable(report_ls$conv_ls$harm_summary_tb, format = 'html', table.attr = \"class='mini-tbl'\", align = 'lrl')",
    "} else {",
    "  knitr::asis_output('<p><em>No cost conversion notes recorded for this cohort.</em></p>')",
    "}",
    "```",
    "",
    "### 5. Overlapping Metrics",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> Comparisons reporting both a cost-per-QALY result and a monetary summary (<strong>INMB, NMB, ROI, or BCR</strong>) for the exact same intervention, comparator, perspective, and time horizon. Keeping both counts the same result twice in deduplicated sensitivity views; clinical-outcome (CEA) results are always kept.",
    "<br><strong>How to check:</strong> For <em>Omitted (QALY kept)</em> rows, confirm the last column genuinely matches the same comparison. For <em>Kept — confirm if QALY/DALY</em>, confirm the unlabelled Dominant/Dominated row truly measures QALYs/DALYs.",
    "</div>",
    "",
    "```{r overlap_tbl}",
    "make_reviewer_dt(report_ls$overlap_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_overlapping_metrics'), page_len_1L_int = 20L, hide_cols_chr = c('Sheet Row'))",
    "```",
    "",
    "### 6. Fixes Already Made",
    "",
    "<div class='callout'>",
    "<strong>For your reference only (no action needed):</strong> `r report_ls$history_intro_1L`",
    "</div>",
    "",
    "```{r history_tbl}",
    "make_reviewer_dt(report_ls$history_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_fixes_already_made'), page_len_1L_int = 20L, hide_cols_chr = c('Sheet Row'))",
    "```",
    "",
    "### 7. Study Index",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> One summary row per study, leading with <strong>Author / Year</strong> and sorted so studies with logged notes, sheet mismatches, index issues, read warnings, and disagreements appear first.",
    "</div>",
    "",
    "```{r study_tbl}",
    "make_reviewer_dt(report_ls$study_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_study_index'), page_len_1L_int = 20L, hide_cols_chr = character(0))",
    "```",
    "",
    "### 8. Full Dataset",
    "",
    "<div class='callout'>",
    "<strong>What this page shows:</strong> Complete locked dataset in plain English (every study and every comparison, including rows where reviewers and automated rules agree). Click <strong>Download Excel</strong> to work offline.",
    "</div>",
    "",
    "```{r full_tbl}",
    "make_reviewer_dt(report_ls$full_tb, file_stem_1L_chr = paste0(report_ls$file_stem_1L, '_full_dataset'), page_len_1L_int = 25L, hide_cols_chr = c('Currency (Src)', 'Summary vs. Ext.', 'Index Status', 'Duplicate Check', 'Sheet Row'))",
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
#' @param intl_gt_high_not_ce_1L_lgl Logical; default `TRUE` keeps Table D Note 1 active.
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
    "For International QALY/DALY ICERs above A$96,000, Auto Verdict scores Not CE regardless of CI or probability (matching reviewer coding)."
  } else {
    "Sensitivity mode active: International QALY/DALY ICERs above A$96,000 follow probability and lower-bound CI rules."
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

  intl_agree_n <- sum(intl_base_tb$CE_Review_Status == "Agreed")
  intl_noci_n  <- sum(intl_base_tb$CE_Review_Status == "Verify in paper (no CI extracted)")
  intl_dis_n   <- sum(intl_base_tb$CE_Review_Status == "Action: Check disagreement")
  intl_hi_iss  <- sum(intl_iss_tb$Priority == "High - Check Source")
  intl_pflag_n <- sum(intl_base_tb$Range_In_CI_lgl | intl_base_tb$Prob_Missed_lgl)

  intl_report_ls <- list(
    title_1L            = "International Data Validation — Reviewer Guide",
    subtitle_1L         = "Cost-effectiveness verdict checks, Summary vs. Extended checks, and study index",
    generated_1L        = stamp_1L,
    file_stem_1L        = "INTL_validation",
    rule_note_1L        = rule_note_intl,
    kpis_ls             = list(
      list(label = "Studies / Comparisons",  value = sprintf("%s / %s", format(dplyr::n_distinct(intl_base_tb$Study_ID), big.mark = ","), format(nrow(intl_base_tb), big.mark = ",")), sub = sprintf("%s kept in deduplicated view", format(sum(intl_base_tb$Kept_CUA_Rule == "Kept"), big.mark = ",")), accent = "#0f3d5e"),
      list(label = "Agreed + No-CI Check",   value = sprintf("%.1f%%", 100 * (intl_agree_n + intl_noci_n) / nrow(intl_base_tb)), sub = sprintf("%d agreed + %d missing-CI spot-checks", intl_agree_n, intl_noci_n), accent = "#0d9488"),
      list(label = "Disagreements",          value = format(intl_dis_n, big.mark = ","), sub = sprintf("%.1f%% of all comparisons", 100 * intl_dis_n / nrow(intl_base_tb)), accent = "#dc2626"),
      list(label = "Sheet Mismatches",       value = sprintf("%d H / %d M", intl_conv_ls$n_row_high, intl_conv_ls$n_row_med), sub = sprintf("Currency indices: %d H / %d M", intl_conv_ls$n_idx_high, intl_conv_ls$n_idx_med), accent = "#d97706"),
      list(label = "Text-Read Warnings",     value = format(intl_pflag_n, big.mark = ","), sub = sprintf("%d range-in-CI, %d prob not read", sum(intl_base_tb$Range_In_CI_lgl), sum(intl_base_tb$Prob_Missed_lgl)), accent = "#7c3aed"),
      list(label = "Fixes Already Made",     value = format(nrow(intl_hist_tb), big.mark = ","), sub = "Verdict alignments completed", accent = "#6366f1")
    ),
    actions_ls          = list(
      list(title = "Priority Issues",         count = paste0(intl_hi_iss, " high"),    desc = "Notes, opposite verdicts, missing units & read warnings", tab_prefix = "2."),
      list(title = "CE Assessment",           count = paste0(intl_dis_n, " rows"),     desc = "Side-by-side comparisons where verdicts differ",          tab_prefix = "3."),
      list(title = "Currency & Sheet Checks", count = paste0(intl_conv_ls$n_idx_high + intl_conv_ls$n_idx_med, " idx"), desc = "PPP/CPI indices & Summary vs. Extended checks", tab_prefix = "4."),
      list(title = "Study Index",             count = paste0(dplyr::n_distinct(intl_base_tb$Study_ID), " studies"), desc = "Look up any paper by Author / Year", tab_prefix = "7.")
    ),
    scope_tb            = dplyr::bind_rows(
      calculate_scope_row_tb(intl_base_tb, "Full baseline (all comparisons)"),
      calculate_scope_row_tb(dplyr::filter(intl_base_tb, .data$Kept_CUA_Rule == "Kept"), "Deduplicated sensitivity (QALY kept; clinical outcomes retained)")
    ),
    cm_heading_1L       = "Reviewer Verdict vs. Auto Verdict — Full Baseline (1,162 comparisons)",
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
      "The 38 verdict realignments completed before locking this dataset (across 13 studies), fixing multi-result cells where item numbering restarted. Zero comparisons were added or removed."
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

  aus_agree_n  <- sum(aus_base_tb$CE_Review_Status == "Agreed")
  aus_noci_n   <- sum(aus_base_tb$CE_Review_Status == "Verify in paper (no CI extracted)")
  aus_dis_n    <- sum(aus_base_tb$CE_Review_Status == "Action: Check disagreement")
  aus_hi_iss   <- sum(aus_iss_tb$Priority == "High - Check Source")
  aus_pflag_n  <- sum(aus_base_tb$Range_In_CI_lgl | aus_base_tb$Prob_Missed_lgl)

  aus_report_ls <- list(
    title_1L            = "Australia Data Validation — Reviewer Guide",
    subtitle_1L         = "Cost-effectiveness verdict checks, Summary vs. Extended checks, and perspectives",
    generated_1L        = stamp_1L,
    file_stem_1L        = "AUS_validation",
    rule_note_1L        = "Australia applies standard probability and 95% CI rules across all ICER thresholds.",
    kpis_ls             = list(
      list(label = "Studies / Comparisons",  value = sprintf("%d / %d (%d)", dplyr::n_distinct(aus_base_tb$Study_ID), nrow(aus_base_tb), nrow(aus_prio_b)), sub = "All perspectives (primary perspective in brackets)", accent = "#0f3d5e"),
      list(label = "Agreed + No-CI Check",   value = sprintf("%.1f%%", 100 * (aus_agree_n + aus_noci_n) / nrow(aus_base_tb)), sub = sprintf("%d agreed + %d missing-CI spot-checks", aus_agree_n, aus_noci_n), accent = "#0d9488"),
      list(label = "Disagreements",          value = format(aus_dis_n, big.mark = ","), sub = sprintf("%.1f%% of all comparisons", 100 * aus_dis_n / nrow(aus_base_tb)), accent = "#dc2626"),
      list(label = "Sheet Mismatches",       value = sprintf("%d H / %d M", aus_conv_ls$n_row_high, aus_conv_ls$n_row_med), sub = sprintf("Currency indices: %d H / %d M", aus_conv_ls$n_idx_high, aus_conv_ls$n_idx_med), accent = "#d97706"),
      list(label = "Text-Read Warnings",     value = format(aus_pflag_n, big.mark = ","), sub = sprintf("%d range-in-CI, %d prob not read", sum(aus_base_tb$Range_In_CI_lgl), sum(aus_base_tb$Prob_Missed_lgl)), accent = "#7c3aed"),
      list(label = "Fixes Already Made",     value = format(nrow(aus_hist_tb), big.mark = ","), sub = "Valid Healthcare rows restored", accent = "#16a34a")
    ),
    actions_ls          = list(
      list(title = "Priority Issues",         count = paste0(aus_hi_iss, " high"),    desc = "Citation notes, sheet mismatches & read warnings",   tab_prefix = "2."),
      list(title = "CE Assessment",           count = paste0(aus_dis_n, " rows"),     desc = "Side-by-side comparisons where verdicts differ",     tab_prefix = "3."),
      list(title = "Currency & Sheet Checks", count = paste0(aus_conv_ls$n_row_high + aus_conv_ls$n_row_med, " row(s)"), desc = "Exact Summary vs. Extended values per comparison", tab_prefix = "4."),
      list(title = "Study Index",             count = paste0(dplyr::n_distinct(aus_base_tb$Study_ID), " studies"), desc = "Look up any paper by Author / Year", tab_prefix = "7.")
    ),
    scope_tb            = dplyr::bind_rows(
      calculate_scope_row_tb(aus_base_tb, "All perspectives — full baseline"),
      calculate_scope_row_tb(aus_prio_b,  "Primary perspective (Healthcare > Payer > Societal) — baseline"),
      calculate_scope_row_tb(dplyr::filter(aus_base_tb, .data$Kept_CUA_Rule == "Kept"), "All perspectives — deduplicated sensitivity (QALY kept)"),
      calculate_scope_row_tb(dplyr::filter(aus_prio_b,  .data$Kept_CUA_Rule == "Kept"), "Primary perspective — deduplicated sensitivity (QALY kept)")
    ),
    cm_heading_1L       = "Reviewer Verdict vs. Auto Verdict — All Perspectives (114 comparisons)",
    cm_ls               = calculate_confusion_mat_ls(aus_base_tb),
    cm_extra_heading_1L = "Reviewer Verdict vs. Auto Verdict — Primary Perspective (88 comparisons)",
    cm_extra_ls         = calculate_confusion_mat_ls(aus_prio_b),
    issues_tb           = aus_iss_tb,
    tier_sum_tb         = calculate_tier_summary_tb(aus_base_tb),
    disagree_sum_tb     = make_disagreement_summary_tb(aus_base_tb),
    ce_check_tb         = make_ce_check_tb(aus_base_tb, show_priority_col_lgl = TRUE),
    conv_ls             = aus_conv_ls,
    overlap_tb          = make_overlap_review_tb(aus_base_tb, show_priority_col_lgl = TRUE),
    history_intro_1L    = "Five valid Healthcare comparisons previously excluded by an overly strict cross-check rule were restored to the locked Australian dataset.",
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





