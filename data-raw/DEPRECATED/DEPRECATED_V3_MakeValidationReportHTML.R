# Generate standalone, reviewer-friendly interactive HTML validation reports:
#   - INTL_Input_Validation_Review.html
#   - AUS_Input_Validation_Review.html
# Built for human reviewers with zero compendium-library or R knowledge assumed:
#   - 4-tier record-set filter on comparison tabs:
#       1 per Intervention | 1 per Comparison (Default) | Priority (ICER over INMB/CBA) | All Records
#   - Medication-only intervention scope exclusion & audit trail
#   - Dropped-result count columns per comparison and per intervention
#   - Plain-English headers with JSON hover tooltips, status badges, and row-specific explanations
#   - Collapsible Original Summary Cell in browser (clean full text in Search & Excel)
#   - Composable Quick Filter pills + Reset button + WYSIWYG filtered Excel/CSV exports
#   - Clickable Study Index drill-down to Full Dataset
# Uses ready4fun verb prefixes: assert_, get_, transform_, calculate_, add_, make_, knit_, write_, print_
# Writes ZERO files into the local compendium repo.

# ---- Assert ----

#' Assert required packages and Pandoc availability for standalone HTML rendering
#' @return Invisibly returns `TRUE`.
assert_html_review_deps <- function() {
  req_pkgs_chr <- c("rmarkdown", "knitr", "htmltools", "jsonlite", "DT", "dplyr", "tidyr", "stringr")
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

#' Get an object from the global environment or fall back to a locked RDS file
#' @param obj_nm_1L_chr Object name in `.GlobalEnv`.
#' @param rds_nm_1L_chr RDS filename inside `lock_dir_1L_chr`.
#' @param lock_dir_1L_chr Directory containing locked RDS files.
#' @return Loaded R object or `NULL` if absent.
get_cached_ls <- function(obj_nm_1L_chr, rds_nm_1L_chr, lock_dir_1L_chr = NULL) {
  if (exists(obj_nm_1L_chr, envir = .GlobalEnv) && !is.null(get(obj_nm_1L_chr, envir = .GlobalEnv))) {
    return(get(obj_nm_1L_chr, envir = .GlobalEnv))
  }
  if (!is.null(lock_dir_1L_chr) && nzchar(lock_dir_1L_chr)) {
    p_1L <- file.path(lock_dir_1L_chr, rds_nm_1L_chr)
    if (file.exists(p_1L)) return(readRDS(p_1L))
  }
  NULL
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

# ---- Transform (Text, Keys & Formatting) ----

#' Transform messy line breaks and excess whitespace into readable single-line text
#' @param x Character vector.
#' @return Cleaned character vector.
transform_clean_text_chr <- function(x) {
  z <- gsub(":[[:blank:]]*[\r\n]+[[:blank:]]*", ": ", as.character(x))
  z <- gsub("[\r\n]+", " | ", z)
  z <- stringr::str_squish(z)
  z[!nzchar(z)] <- NA_character_
  z
}

#' Transform multi-block Raw_Sum_CE_2024 extracts into scannable plain text with block breaks
#' @param x Character vector of raw summary cell extracts.
#' @return Plain UTF-8 text preserving newlines between `---` blocks.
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

#' Transform arm label to canonical matching base (strips parenthetical notes)
#' @param x Character vector of intervention or comparator names.
#' @return Lowercase squished character vector.
transform_arm_base_chr <- function(x) {
  z <- tolower(stringr::str_squish(dplyr::coalesce(as.character(x), "")))
  z <- gsub("\\s*\\([^)]*\\)", "", z)
  stringr::str_squish(z)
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

# ---- Calculate (Time Horizon & Medication-Only Detection) ----

#' Calculate comparable time horizon in years for hierarchy ranking
#' @param horizon_chr Character vector of time horizon labels.
#' @return Numeric vector in years (`Inf` for lifetime, `-Inf` for missing/unparseable).
calculate_horizon_yrs_dbl <- function(horizon_chr) {
  z <- tolower(stringr::str_squish(dplyr::coalesce(as.character(horizon_chr), "")))
  out_dbl <- rep(-Inf, length(z))

  is_life <- grepl("\\blife[- ]?time\\b|\\buntil\\s+death\\b|\\bwhole\\s+life\\b", z)
  out_dbl[is_life] <- Inf

  idx_num <- which(
    !is_life & nzchar(z) &
      !grepl("^(not\\s+stated|not\\s+reported|nr|na|unclear|unspecified|—)$", z)
  )
  for (i in idx_num) {
    s <- z[i]
    nums <- suppressWarnings(as.numeric(unlist(regmatches(s, gregexpr("\\d+(?:\\.\\d+)?", s)))))
    nums <- nums[!is.na(nums)]
    if (length(nums) == 0L) next
    val <- max(nums)

    mult <- dplyr::case_when(
      grepl("\\byear|\\byrs?\\b", s)             ~ 1,
      grepl("\\bmonth|\\bmths?\\b|\\bmos?\\b", s) ~ 1 / 12,
      grepl("\\bweek|\\bwks?\\b", s)             ~ 1 / 52,
      grepl("\\bday|\\bdays\\b", s)              ~ 1 / 365.25,
      TRUE                                       ~ NA_real_
    )
    if (!is.na(mult)) out_dbl[i] <- val * mult
  }
  out_dbl
}

#' Calculate whether an arm label represents standalone pharmacotherapy/medication only
#' @param arm_chr Character vector of intervention or comparator names.
#' @return Logical vector (`TRUE` for pure medication arms like `SSRI`, `Pharmacotherapy alone`,
#'   `ADM monotherapy`, `ADM + antipsychotic`; `FALSE` for combined psychosocial + medication arms like `CBT + SSRI`).
calculate_med_only_arm_lgl <- function(arm_chr) {
  base_chr <- transform_arm_base_chr(arm_chr)
  med_pat  <- paste0(
    "^(?:(?:oral|generic|standard|usual|adjunctive|continuation|maintenance|first[- ]?line|second[- ]?line|combined|combination|acute)\\s+)*",
    "(?:pharmacotherap\\w*|ssris?|snris?|tcas?|maois?|adms?|antidepressant\\w*|antipsychotic\\w*|medication\\w*|meds?|",
    "drug(?:\\s+therap\\w*)?|mood\\s+stabilis\\w*|mood\\s+stabiliz\\w*|benzodiazepin\\w*|",
    "fluoxetine|sertraline|citalopram|escitalopram|paroxetine|fluvoxamine|venlafaxine|desvenlafaxine|duloxetine|",
    "bupropion|mirtazapine|amitriptyline|imipramine|nortriptyline|clomipramine|trazodone|vortioxetine|agomelatine|",
    "lithium|valproate|lamotrigine|quetiapine|olanzapine|risperidone|aripiprazole|clozapine|haloperidol|",
    "methylphenidate|atomoxetine|dexamphetamine|lisdexamfetamine|ketamine|esketamine)",
    "(?:\\s+(?:alone|only|monotherapy|therapy|treatment|medication|medications))?$"
  )
  vapply(base_chr, function(s) {
    if (!nzchar(s) || s %in% c("na", "<na>", "not stated", "—")) return(FALSE)
    parts <- trimws(unlist(strsplit(s, "\\s*(?:\\+|&|/|\\band\\b|\\bwith\\b|\\bplus\\b)\\s*", perl = TRUE)))
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0L) return(FALSE)
    all(grepl(med_pat, parts, perl = TRUE))
  }, logical(1L))
}

#' Calculate numeric perspective priority rank from a configurable preference sequence
#' @param persp_chr Character vector of perspective labels.
#' @param persp_priority_chr Character permutation of `c("Societal", "Healthcare", "Payer")`.
#' @return Integer rank vector (`1` = highest priority, `4` = other named perspective, `5` = unspecified/blank).
calculate_persp_rank_int <- function(persp_chr,
                                     persp_priority_chr = c("Societal", "Healthcare", "Payer")) {
  p_raw  <- tolower(stringr::str_squish(dplyr::coalesce(as.character(persp_chr), "")))
  norm_p <- tolower(trimws(as.character(persp_priority_chr)))
  norm_p <- ifelse(
    grepl("health", norm_p), "healthcare",
    ifelse(
      grepl("soc", norm_p), "societal",
      ifelse(grepl("pay|gov|insur", norm_p), "payer", norm_p)
    )
  )
  valid_chr <- c("societal", "healthcare", "payer")
  if (!all(norm_p %in% valid_chr) || length(unique(norm_p)) != 3L) {
    stop("`persp_priority_chr` must be a permutation of c('Societal', 'Healthcare', 'Payer').", call. = FALSE)
  }

  pats_ls <- list(
    societal   = "societal",
    healthcare = "health\\s*care|health\\s*system|provider|nhs|medical",
    payer      = "payer|insurer|third[- ]?party|government|public"
  )

  rank_int <- rep(5L, length(p_raw))
  has_txt  <- nzchar(p_raw) & !grepl("^unspecified$", p_raw)
  rank_int[has_txt] <- 4L

  # Assign lowest priority first so highest priority wins if a label mentions two perspectives
  for (k in rev(seq_along(norm_p))) {
    hit <- grepl(pats_ls[[norm_p[k]]], p_raw)
    rank_int[hit] <- as.integer(k)
  }
  rank_int
}


# ---- Add (4-Tier Record Filtering, Med-Only Scope Exclusion & Official CE QA) ----

#' Add 4-tier record-set flags, medication-only scope flags, and dropped-result counts
#' @param tb Cohort tibble (typically `tagged_tb` from `make_ee_type_filter_ls()`).
#' @param persp_priority_chr Character vector specifying priority perspective order.
#' @return `tb` augmented with `Is_Med_Only_Interv_lgl`, `In_Interv_1perInt_lgl`,
#'   `In_Primary_1perComp_lgl`, `In_Priority_Set_lgl`, `N_Dropped_Tier0_int`,
#'   `N_Dropped_Tier1_int`, `N_Dropped_Tier2_int`, `Drop_Reason_Tier0`,
#'   `Interv_View_Lbl`, `Primary_View_Lbl`, `Priority_View_Lbl`, and `Record_Tier_Key`.
add_record_tier_flags_tb <- function(tb,
                                     persp_priority_chr = c("Societal", "Healthcare", "Payer")) {
  pid_chr   <- as.character(tb[["Paper_id"]])
  iv_raw    <- get_safe_col_chr(tb, "Final_Intervention")
  cp_raw    <- get_safe_col_chr(tb, "Final_Comparator")
  iv_key    <- tolower(stringr::str_squish(dplyr::coalesce(iv_raw, "<NA>")))
  cp_key    <- tolower(stringr::str_squish(dplyr::coalesce(cp_raw, "<NA>")))
  iv_base   <- transform_arm_base_chr(iv_raw)
  cp_base   <- transform_arm_base_chr(cp_raw)

  hor_raw   <- get_safe_col_chr(tb, "Time_Horizon")
  hor_key   <- transform_horizon_safe_chr(hor_raw)
  persp_raw <- tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Perspective"), "")))
  out_raw   <- toupper(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Outcome_Measure"), "")))
  out_clean <- ifelse(out_raw %in% c("", "NA", "NOT STATED", "—"), "", out_raw)
  stat_u    <- toupper(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Statistic_Type"), "")))
  ee_det    <- dplyr::coalesce(get_safe_col_chr(tb, "EE_Type_Detail"), "")
  ce_stat   <- tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Cost_Effectiveness_Status"), "")))
  txt_low   <- tolower(dplyr::coalesce(get_safe_col_chr(tb, "Final_Result_Text"), ""))
  ce_val    <- get_safe_col_num(tb, "Cost_Effectiveness_Value")
  inh_cua   <- if (".inherited_cua" %in% names(tb)) dplyr::coalesce(as.logical(tb[[".inherited_cua"]]), FALSE) else rep(FALSE, nrow(tb))

  # Scope exclusion: standalone medication/pharmacotherapy coded as the active intervention
  is_med_iv <- calculate_med_only_arm_lgl(iv_raw)
  is_med_cp <- calculate_med_only_arm_lgl(cp_raw)

  # Dominant / Dominated / Cost-saving findings are valid ICERs even when numeric ICER is NA
  is_dom_pos <- (ce_stat == "dominant" | (grepl("\\bdominant\\b|cost[- ]?saving", txt_low) &
                                            !grepl("not\\s+cost[- ]?saving|\\bdominated\\b", txt_low)))
  is_dom_neg <- (ce_stat == "dominated" | grepl("\\bdominated\\b", txt_low))
  is_sw      <- grepl("saving\\s+per\\s+(qaly|daly)\\s+loss|per\\s+(qaly|daly)\\s+loss|south[- ]?west|less\\s+costly.*less\\s+effective", txt_low)
  is_dom_any <- is_dom_pos | is_dom_neg | is_sw

  is_inmb     <- stat_u %in% c("INMB", "NMB") | ee_det == "NB" | grepl("\\binmb\\b|\\bnmb\\b|net\\s+(monetary\\s+)?benefit", txt_low)
  is_roi      <- stat_u == "ROI" | grepl("\\broi\\b|return\\s+on\\s+investment", txt_low)
  is_cba_st   <- stat_u %in% c("BCR", "CBA") | ee_det == "CBA_Ratio" | grepl("\\bbcr\\b|benefit[- ]?cost\\s+ratio", txt_low)

  is_not_rep  <- !is_dom_any & !is_inmb & !is_roi & !is_cba_st & (
    ee_det == "Not_Reported" | (grepl("not\\s+reported", txt_low) & is.na(ce_val))
  )
  is_inmb_cba <- !is_not_rep & (is_inmb | is_roi | is_cba_st)
  is_icer     <- !is_not_rep & !is_inmb_cba & (
    stat_u == "ICER" |
      is_dom_any |
      ee_det %in% c("CUA", "CEA", "ICER_Unk") |
      grepl("\\bicer\\b|per\\s+(qaly|daly)", txt_low)
  )

  is_nat_txt <- grepl(
    "point\\s+improved|per\\s+case|responder|perceived\\s+recovery|day\\s+worked|\\bcwly\\b|symptom|remission|episode|avoided|prevented|hospital[- ]?free|relapse|abstinen",
    txt_low
  )
  is_util_row <- out_clean %in% c("QALY", "QALYS", "DALY", "DALYS", "HALY", "HALYS", "HLY", "HLYS", "QALE") |
    (grepl("\\bqalys?\\b|\\bdalys?\\b", txt_low) & !is_nat_txt)

  ee_class <- dplyr::case_when(
    is_not_rep                                                             ~ "NOT_REPORTED",
    !is_inmb_cba & (ee_det == "CUA" | is_util_row | (is_dom_any & inh_cua)) ~ "CUA",
    is_inmb | (is_cba_st & !is_roi)                                        ~ "CBA",
    is_roi                                                                 ~ "ROI",
    !is_inmb_cba & (ee_det == "CEA" | is_nat_txt)                          ~ "CEA",
    is_icer                                                                ~ "ICER_UNK",
    TRUE                                                                   ~ "OTHER"
  )
  ee_rank <- match(ee_class, c("CUA", "CBA", "ROI", "CEA", "ICER_UNK", "OTHER", "NOT_REPORTED"), nomatch = 6L)
  hor_yrs <- calculate_horizon_yrs_dbl(hor_raw)

  persp_rank <- calculate_persp_rank_int(persp_raw, persp_priority_chr = persp_priority_chr)
  persp_sub_rank <- dplyr::case_when(
    grepl("partial", persp_raw)          ~ 3L,
    grepl("assumed|provider", persp_raw) ~ 2L,
    TRUE                                 ~ 1L
  )

  out_rank <- dplyr::case_when(
    out_clean %in% c("QALY", "QALYS") | (grepl("\\bqalys?\\b", txt_low) & !is_nat_txt) ~ 1L,
    out_clean %in% c("DALY", "DALYS") | (grepl("\\bdalys?\\b", txt_low) & !is_nat_txt) ~ 2L,
    nzchar(out_clean)                                                                  ~ 3L,
    TRUE                                                                               ~ 4L
  )

  # Comparator classification for Tier 0 (1 per Intervention):
  #   1. Pure TAU / Usual Care / Standard Care / Routine Care (wins even if TAU is also an intervention arm, e.g. Study 6308)
  #   2. Waitlist / No treatment / Minimal or Attention control (non-active)
  #   3. Single-component pharmacotherapy / medication comparator (non-active; beats psychotherapy monotherapy)
  #   4. Other single-component comparator (non-active)
  #   5. Combination / multi-component comparator (non-active)
  #   6. Single-component active head-to-head comparator (also evaluated as an intervention in same study)
  #   7. Combination active head-to-head comparator
  is_tau_cp <- grepl(
    "^(tau(-o)?|uc|sau|cau|usual\\s+care|standard\\s+care|treatment\\s+as\\s+usual|care\\s+as\\s+usual|routine\\s+(care|case[- ]?finding|practice)|service\\s+as\\s+usual)$",
    cp_base
  )
  is_notx_cp <- grepl(
    "^(wlc|wl|wait[- ]?list(\\s+control)?|waiting\\s+list(\\s+control)?|no\\s+.*|do\\s+nothing|placebo|minimal\\s+.*|attention\\s+control|ac|he|health\\s+education|forum|activity\\s+group|unsupported\\s+digital\\s+control|supported\\s+digital\\s+control)$",
    cp_base
  )
  is_combo_cp <- grepl("\\+|\\band\\b|\\bplus\\b|\\bcombined\\b", cp_base)

  study_ivs_ls <- split(iv_base, pid_chr)
  cp_is_active_lgl <- mapply(function(pid, cb) {
    nzchar(cb) && cb %in% study_ivs_ls[[pid]]
  }, pid_chr, cp_base, USE.NAMES = FALSE)
  cp_is_h2h_lgl <- cp_is_active_lgl & !is_tau_cp

  comp_rank <- dplyr::case_when(
    is_tau_cp                                    ~ 1L,
    !cp_is_h2h_lgl & is_notx_cp                  ~ 2L,
    !cp_is_h2h_lgl & !is_combo_cp & is_med_cp    ~ 3L,
    !cp_is_h2h_lgl & !is_combo_cp                ~ 4L,
    !cp_is_h2h_lgl & is_combo_cp                 ~ 5L,
    cp_is_h2h_lgl  & !is_combo_cp                ~ 6L,
    TRUE                                         ~ 7L
  )

  prio_key <- paste(pid_chr, iv_key, cp_key, hor_key, persp_raw, sep = "||")
  comp_key <- paste(pid_chr, iv_key, cp_key, sep = "||")
  intv_key <- paste(pid_chr, iv_key, sep = "||")

  tmp_tb <- dplyr::tibble(
    .row_ord        = seq_len(nrow(tb)),
    .prio_key       = prio_key,
    .comp_key       = comp_key,
    .intv_key       = intv_key,
    .cp_key         = cp_key,
    .out_clean      = out_clean,
    .is_med_iv      = is_med_iv,
    .is_icer        = is_icer,
    .is_nb_cba      = is_inmb_cba,
    .is_not_rep     = is_not_rep,
    .is_combo_cp    = is_combo_cp,
    .cp_is_h2h      = cp_is_h2h_lgl,
    .comp_rank      = comp_rank,
    .hor_yrs        = hor_yrs,
    .persp_rank     = persp_rank,
    .persp_sub_rank = persp_sub_rank,
    .ee_rank        = ee_rank,
    .out_rank       = out_rank
  ) |>
    # Tier 2: Priority (ICER over INMB/CBA; excludes med-only interventions)
    dplyr::group_by(.data$.prio_key) |>
    dplyr::mutate(
      .has_any_icer = any(.data$.is_icer & !.data$.is_med_iv),
      .same_out_icer = vapply(seq_len(dplyr::n()), function(j) {
        if (!.data$.is_nb_cba[j]) return(FALSE)
        oc <- .data$.out_clean[j]
        if (!nzchar(oc)) return(.data$.has_any_icer[j])
        any(.data$.is_icer & !.data$.is_med_iv & (.data$.out_clean == oc | !nzchar(.data$.out_clean)))
      }, logical(1L)),
      In_Priority_Set_lgl = !.data$.is_med_iv & !(.data$.is_nb_cba & .data$.same_out_icer),
      N_Dropped_Tier2_int = as.integer(sum(!.data$In_Priority_Set_lgl))
    ) |>
    dplyr::ungroup() |>
    # Tier 1: 1 per Comparison (Study x Intervention x Comparator; excludes med-only interventions)
    dplyr::group_by(.data$.comp_key) |>
    dplyr::arrange(
      .data$.is_med_iv,
      .data$.is_not_rep,
      dplyr::desc(.data$.hor_yrs),
      .data$.persp_rank,
      .data$.persp_sub_rank,
      .data$.ee_rank,
      .data$.out_rank,
      dplyr::desc(.data$.is_icer),
      .data$.row_ord,
      .by_group = TRUE
    ) |>
    dplyr::mutate(
      In_Primary_1perComp_lgl = !.data$.is_med_iv & dplyr::row_number() == 1L,
      N_Dropped_Tier1_int     = as.integer(dplyr::n() - sum(.data$In_Primary_1perComp_lgl))
    ) |>
    dplyr::ungroup() |>
    # Tier 0: 1 per Intervention (Study x Intervention; applies comparator hierarchy, then Tier 1 cascade)
    dplyr::group_by(.data$.intv_key) |>
    dplyr::arrange(
      .data$.is_med_iv,
      .data$.is_not_rep,
      .data$.comp_rank,
      dplyr::desc(.data$.hor_yrs),
      .data$.persp_rank,
      .data$.persp_sub_rank,
      .data$.ee_rank,
      .data$.out_rank,
      dplyr::desc(.data$.is_icer),
      .data$.row_ord,
      .by_group = TRUE
    ) |>
    dplyr::mutate(
      In_Interv_1perInt_lgl = !.data$.is_med_iv & dplyr::row_number() == 1L,
      N_Dropped_Tier0_int   = as.integer(dplyr::n() - sum(.data$In_Interv_1perInt_lgl)),
      .kept_cp_key          = dplyr::first(.data$.cp_key),
      .kept_comp_rank       = dplyr::first(.data$.comp_rank),
      Drop_Reason_Tier0     = dplyr::case_when(
        .data$.is_med_iv                                                         ~ "Excluded: medication-only intervention (out of scope)",
        .data$In_Interv_1perInt_lgl & .data$.cp_is_h2h                           ~ "Kept (head-to-head comparator only)",
        .data$In_Interv_1perInt_lgl                                              ~ "Kept",
        .data$.cp_key == .data$.kept_cp_key                                      ~ "Dropped: alternate horizon/perspective/metric (same comparator)",
        .data$.cp_is_h2h                                                         ~ "Dropped: active head-to-head comparator",
        .data[[".kept_comp_rank"]] == 1L & .data[[".comp_rank"]] > 1L            ~ "Dropped: secondary to TAU / Standard care",
        .data[[".kept_comp_rank"]] == 2L & .data[[".comp_rank"]] > 2L            ~ "Dropped: secondary to Waitlist / No treatment",
        .data$.is_combo_cp                                                       ~ "Dropped: more complex combination comparator",
        .data$.kept_comp_rank == 3L & .data$.comp_rank == 4L                     ~ "Dropped: psychotherapy comparator vs. pharmacotherapy",
        TRUE                                                                     ~ "Dropped: secondary comparator (tier hierarchy)"
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$.row_ord)

  dplyr::mutate(
    tb,
    Is_Med_Only_Interv_lgl  = tmp_tb$.is_med_iv,
    In_Interv_1perInt_lgl   = tmp_tb$In_Interv_1perInt_lgl,
    In_Primary_1perComp_lgl = tmp_tb$In_Primary_1perComp_lgl,
    In_Priority_Set_lgl     = tmp_tb$In_Priority_Set_lgl,
    N_Dropped_Tier0_int     = tmp_tb$N_Dropped_Tier0_int,
    N_Dropped_Tier1_int     = tmp_tb$N_Dropped_Tier1_int,
    N_Dropped_Tier2_int     = tmp_tb$N_Dropped_Tier2_int,
    Drop_Reason_Tier0       = tmp_tb$Drop_Reason_Tier0,
    Interv_View_Lbl         = ifelse(tmp_tb$In_Interv_1perInt_lgl,   "Yes", "No"),
    Primary_View_Lbl        = ifelse(tmp_tb$In_Primary_1perComp_lgl, "Yes", "No"),
    Priority_View_Lbl       = ifelse(tmp_tb$In_Priority_Set_lgl,     "Yes", "No"),
    Record_Tier_Key         = trimws(paste(
      ifelse(tmp_tb$In_Interv_1perInt_lgl,   "T0_INTERVENTION", ""),
      ifelse(tmp_tb$In_Primary_1perComp_lgl, "T1_PRIMARY",      ""),
      ifelse(tmp_tb$In_Priority_Set_lgl,     "T2_PRIORITY",     ""),
      "T3_ALL"
    ))
  )
}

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

  p_low_ge  <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_low_1L)
  p_low_lt  <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_low_1L)
  p_mid_ge  <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_high_1L)
  p_mid_lt  <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_high_1L)
  p_high_ge <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_high_1L)
  p_high_lt <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_high_1L)

  is_sw <- sw_col | grepl("saving\\s+per\\s+(qaly|daly)\\s+loss|per\\s+(qaly|daly)\\s+loss|south[- ]?west|less\\s+costly.*less\\s+effective", txt_low)
  is_nat_text <- grepl(
    "point\\s+improved|per\\s+case|responder|perceived\\s+recovery|day\\s+worked|\\bcwly\\b|symptom|remission|episode|avoided|prevented|hospital[- ]?free|relapse|abstinen",
    txt_low
  )
  is_util_col <- out_u %in% c("QALY", "QALYS", "DALY", "DALYS", "HALY", "HALYS", "HLY", "HLYS", "QALE")
  is_util_txt <- grepl("\\bqalys?\\b|\\bdalys?\\b", txt_low) & !is_nat_text
  is_util     <- is_util_col | is_util_txt

  is_dom_pos <- (ce_stat == "dominant" | (grepl("\\bdominant\\b|cost[- ]?saving", txt_low) &
                                            !grepl("not\\s+cost[- ]?saving|\\bdominated\\b|saving\\s+per\\s+(qaly|daly)\\s+loss", txt_low))) & !is_sw
  is_dom_neg <- (ce_stat == "dominated" | grepl("\\bdominated\\b", txt_low)) & !is_sw

  is_not_rep <- !(is_dom_pos | is_dom_neg | is_sw) & grepl("not\\s+reported", txt_low) & is.na(ce_val)
  is_nb      <- stat_u %in% c("INMB", "NMB") | grepl("\\binmb\\b|\\bnmb\\b|net\\s+(monetary\\s+)?benefit", txt_low)
  is_ratio   <- stat_u %in% c("ROI", "BCR")  | grepl("\\broi\\b|\\bbcr\\b|return\\s+on\\s+investment|benefit[- ]?cost\\s+ratio", txt_low)
  roi_val    <- dplyr::if_else(is_ratio & grepl("%", txt_raw) & !is.na(ce_val) & ce_val > 10, ce_val / 100, ce_val)

  range_in_ci_lgl <- has_ci &
    grepl("\\bto\\b|\\u2013|\\u2014", txt_low) &
    !grepl("95%|\\bci\\b|\\bcri?\\b|cred|confidence|uncertainty", txt_low)
  prob_missed_lgl <- !has_prob &
    grepl("probab|chance", txt_low) &
    !grepl(
      "probabilit(y|ies)\\s*(is|was|were|:)?\\s*(not\\s+reported|nr\\b|unavailable|unknown)|no\\s+probabilit|probabilit(y|ies)\\s+of\\s+(remission|relapse|recovery|response|hospital|suicide|death|dropout)",
      txt_low
    )

  off_chr <- dplyr::case_when(
    is_not_rep ~ NA_character_,
    is_nb & !is.na(ce_val) & ce_val > 0 & has_ci & ce_lo > 0 ~ "CE",
    is_nb & !is.na(ce_val) & ce_val < 0 & has_ci & ce_hi < 0 ~ "Not CE",
    is_nb & !is.na(ce_val) & has_ci & ce_lo <= 0 & ce_hi >= 0 ~ "Uncertain",
    is_nb & !is.na(ce_val) & !has_ci & !has_prob ~ "Uncertain",
    is_nb ~ "Uncertain",
    is_ratio & !is.na(roi_val) & roi_val > 1 & !has_ci & !has_prob ~ "Read paper and make judgement call, check with CM if still unsure",
    is_ratio & !is.na(roi_val) & roi_val < 1 & !has_ci & !has_prob ~ "Not CE",
    is_ratio ~ "Uncertain",
    !is_util & is_dom_pos ~ "CE",
    !is_util & is_dom_neg ~ "Not CE",
    !is_util ~ "Uncertain",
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

  aud_1L   <- paste0("A", intToUtf8(36L))
  ci_txt   <- ifelse(has_ci,   paste0("95% CI [", aud_1L, transform_fmt_amt_chr(ce_lo), " to ", aud_1L, transform_fmt_amt_chr(ce_hi), "]"), "")
  prob_txt <- ifelse(has_prob, paste0("CE probability ", round(100 * prob_ce), "%", ifelse(!is.na(prob_wtp), paste0(" at ", aud_1L, transform_fmt_amt_chr(prob_wtp)), "")), "")
  ev_txt   <- dplyr::case_when(
    nzchar(prob_txt) & nzchar(ci_txt) ~ paste0(prob_txt, "; ", ci_txt),
    nzchar(prob_txt)                  ~ prob_txt,
    nzchar(ci_txt)                    ~ ci_txt,
    TRUE                              ~ "no 95% CI or CE probability extracted"
  )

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

  why_base <- dplyr::case_when(
    is_not_rep ~ "Result entered as 'Not reported' or has no numeric value.",
    is.na(off_chr) ~ "Insufficient numeric details extracted to apply automated CE rules.",
    status_chr == "Agreed" ~ paste0("Reviewer and rules agree (", off_chr, "; ", ev_txt, ")."),
    is_nb & !has_ci & !has_prob ~ paste0(
      "Net benefit is ", ifelse(ce_val > 0, "positive", "negative"),
      " with no 95% CI extracted (rules default to Uncertain). Confirm in paper whether the CI crosses ", aud_1L, "0."
    ),
    is_nb ~ paste0("Net benefit with ", ev_txt, " -> rules assign ", off_chr, "."),
    is_ratio & off_chr == "Read paper and make judgement call, check with CM if still unsure" ~
      "ROI / BCR > 1 with no uncertainty interval — protocol asks reviewers to read the paper and make a judgement call.",
    is_ratio ~ paste0("ROI / BCR (", transform_fmt_amt_chr(roi_val), ") with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is_util & is_nat_text ~ "Clinical / natural-unit outcome (not QALY/DALY) and not Dominant/Dominated — protocol marks Uncertain pending reviewer judgement.",
    !is_util & !is_nat_text ~ "Outcome unit (e.g., QALY vs. clinical scale) was not detected in this row — confirm what unit the ICER uses.",
    is_util & !is_dom_pos & !is_dom_neg & !is_sw & !is.na(ce_val) & ce_val < 0 ~
      "Negative ICER without 'Dominant' or 'saving per QALY loss' wording — confirm in paper whether it is cost-saving (better) or dominated (worse).",
    is_sw ~ paste0("Less costly & less effective (south-west quadrant): saving per QALY lost (", aud_1L, transform_fmt_amt_chr(abs(ce_val)), ") compared against ", aud_1L, "64,000 -> ", off_chr, "."),
    is_dom_neg ~ "Dominated (higher cost, worse outcomes) -> rules assign Not CE.",
    is_dom_pos & !has_ci & !has_prob ~ "Dominant / cost-saving, but no 95% CI or probability was extracted (rules default to Uncertain). Confirm uncertainty in paper.",
    is_dom_pos ~ paste0("Dominant / cost-saving with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val < t_low_1L & !has_ci & !has_prob ~
      paste0("Point estimate (", aud_1L, transform_fmt_amt_chr(ce_val), ") is below ", aud_1L, "64,000, but no 95% CI or probability was extracted (rules default to Uncertain). Confirm uncertainty in paper."),
    !is.na(ce_val) & ce_val < t_low_1L ~
      paste0("Point estimate (", aud_1L, transform_fmt_amt_chr(ce_val), ") is below ", aud_1L, "64,000 with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L & !has_ci & !has_prob ~
      paste0("Point estimate (", aud_1L, transform_fmt_amt_chr(ce_val), ") is between ", aud_1L, "64,000 and ", aud_1L, "96,000, with no 95% CI/probability extracted -> rules default to Uncertain."),
    !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L ~
      paste0("Point estimate (", aud_1L, transform_fmt_amt_chr(ce_val), ") is between ", aud_1L, "64,000 and ", aud_1L, "96,000 with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val > t_high_1L & is_intl_1L & intl_gt_high_not_ce_1L_lgl ~
      paste0("Point estimate (", aud_1L, transform_fmt_amt_chr(ce_val), ") exceeds ", aud_1L, "96,000/QALY -> rules assign Not CE for International studies."),
    !is.na(ce_val) & ce_val > t_high_1L ~
      paste0("Point estimate (", aud_1L, transform_fmt_amt_chr(ce_val), ") exceeds ", aud_1L, "96,000/QALY with ", ev_txt, " -> rules assign ", off_chr, "."),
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
#' @param tier_lookup_tb Optional tibble keyed by `(.k, .kd)` with 4-tier flags and dropped counts.
#' @return Named list with `row_checks_tb`, `paper_index_flags_tb`, `comp_display_tb`,
#'   `papers_display_tb`, `harm_summary_tb`, and summary counts.
make_currency_conv_ls <- function(cohort_ls, author_year_tb, tier_lookup_tb = NULL) {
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

  if (!is.null(tier_lookup_tb) && is.data.frame(tier_lookup_tb) && nrow(tier_lookup_tb) > 0L) {
    cl_k <- dplyr::left_join(cl_k, tier_lookup_tb, by = c(".k", ".kd"))
  } else {
    cl_k <- dplyr::mutate(
      cl_k,
      N_Dropped_Tier0_int = NA_integer_,
      N_Dropped_Tier1_int = NA_integer_,
      N_Dropped_Tier2_int = NA_integer_,
      Interv_View_Lbl     = "Yes",
      Primary_View_Lbl    = "Yes",
      Priority_View_Lbl   = "Yes",
      Record_Tier_Key     = "T0_INTERVENTION T1_PRIMARY T2_PRIORITY T3_ALL"
    )
  }

  has_aud_rows       <- !is.null(aud_tb) && is.data.frame(aud_tb) && nrow(aud_tb) > 0L
  matched_aud_list   <- list()
  unmatched_aud_list <- list()

  if (has_aud_rows) {
    for (ai in seq_len(nrow(aud_tb))) {
      ar      <- aud_tb[ai, , drop = FALSE]
      a_pid   <- as.character(ar[["Paper_id"]][1L])
      a_persp <- tolower(stringr::str_squish(dplyr::coalesce(as.character(ar[["Perspective"]][1L]), "<NA>")))
      a_hor   <- transform_horizon_safe_chr(get_safe_col_chr(ar, "Time_Horizon")[1L])
      a_out   <- tolower(stringr::str_squish(dplyr::coalesce(as.character(ar[["Outcome_Measure"]][1L]), "<NA>")))
      a_imp   <- suppressWarnings(as.numeric(ar[["Reviewer_Implied_Factor"]][1L]))
      a_off   <- suppressWarnings(as.numeric(ar[["Official_Track_Factor"]][1L]))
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

  row_checks_tb <- dplyr::transmute(row_joined_tb, .k, .kd, Row_Check_Status, Row_Check_Note)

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
    dplyr::left_join(
      dplyr::select(src_ext_df, "Paper_id", ".summary_row_id", "Source_Extract"),
      by = c(".pid" = "Paper_id", ".sr_chr" = ".summary_row_id")
    )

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
      `Dropped (1/Interv)`                       = .data$N_Dropped_Tier0_int,
      `Dropped (1/Comp)`                         = .data$N_Dropped_Tier1_int,
      `Dropped (Priority)`                       = .data$N_Dropped_Tier2_int,
      `Primary (1/Interv)`                       = dplyr::coalesce(.data$Interv_View_Lbl, "Yes"),
      `Primary (1/Comp)`                         = dplyr::coalesce(.data$Primary_View_Lbl, "Yes"),
      `Priority Set`                             = dplyr::coalesce(.data$Priority_View_Lbl, "Yes"),
      `Currency / Yr`                            = trimws(paste(dplyr::coalesce(.data$Source_Currency_P3, "—"), dplyr::coalesce(.data$Source_Price_Year_P3, ""))),
      `Sheet Row`                                = .data$.ref_code,
      Record_Tier_Key                            = dplyr::coalesce(.data$Record_Tier_Key, "T0_INTERVENTION T1_PRIMARY T2_PRIORITY T3_ALL")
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
        `Dropped (1/Interv)`                       = NA_integer_,
        `Dropped (1/Comp)`                         = NA_integer_,
        `Dropped (Priority)`                       = NA_integer_,
        `Primary (1/Interv)`                       = "Yes",
        `Primary (1/Comp)`                         = "Yes",
        `Priority Set`                             = "Yes",
        `Currency / Yr`                            = .data$Aud_Currency,
        `Sheet Row`                                = "Unmatched",
        Record_Tier_Key                            = "T0_INTERVENTION T1_PRIMARY T2_PRIORITY T3_ALL"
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
      `Index Summary`    = .data$Index_Summary,
      `Empirical Factor` = transform_fmt_num_chr(.data$Emp_Factor, 3L),
      `Empirical Spread` = ifelse(is.na(.data$Emp_Rel_Spread), "—", sprintf("%.1f%%", 100 * .data$Emp_Rel_Spread)),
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
      ) |>
      dplyr::select("Plain Meaning", "Rows", `Technical Tag` = "Flag")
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
#' @param tagged_tb Tibble from `make_ee_type_filter_ls()$tagged_tb` (optionally pre-flagged by `add_record_tier_flags_tb()`).
#' @param src_ctx_tb Tibble from `get_source_context_tb()`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param conv_ls Output list from `make_currency_conv_ls()`.
#' @param is_intl_1L Logical; `TRUE` for International cohort.
#' @param intl_gt_high_not_ce_1L_lgl Logical; Table D Note 1 toggle.
#' @param prio_tb Optional Australia priority-perspective tibble.
#' @param persp_priority_chr Character vector specifying priority perspective order.
#' @return Clean reviewer-facing tibble with 1:1 row parity to `tagged_tb`.
transform_reviewer_base_tb <- function(tagged_tb,
                                       src_ctx_tb,
                                       author_year_tb,
                                       conv_ls,
                                       is_intl_1L                 = TRUE,
                                       intl_gt_high_not_ce_1L_lgl = TRUE,
                                       prio_tb                    = NULL,
                                       persp_priority_chr         = c("Societal", "Healthcare", "Payer")) {
  tiered_tb <- if ("In_Interv_1perInt_lgl" %in% names(tagged_tb)) {
    tagged_tb
  } else {
    add_record_tier_flags_tb(tagged_tb, persp_priority_chr = persp_priority_chr)
  }
  qa_tb <- add_official_ce_qa_tb(
    tb                         = tiered_tb,
    is_intl_1L                 = is_intl_1L,
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl
  )
  qa_k    <- transform_row_key_tb(qa_tb)
  sr_chr  <- get_safe_col_chr(qa_tb, ".summary_row_id", NA_character_)
  ro_chr  <- get_safe_col_chr(qa_tb, ".src_row_ord", NA_character_)
  ref_chr <- ifelse(!is.na(ro_chr), paste0("Row ", sr_chr, " (#", ro_chr, ")"), paste0("Row ", sr_chr))

  in_aus_prio_chr <- if (!is.null(prio_tb)) {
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
    .k                      = qa_k[[".k"]],
    .kd                     = qa_k[[".kd"]],
    Study_ID                = as.character(qa_tb[["Paper_id"]]),
    .summary_row_id         = sr_chr,
    Ref_Code                = ref_chr,
    Perspective             = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Perspective")), "Unspecified"),
    Time_Horizon            = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Time_Horizon")), "Not stated"),
    Intervention            = interv_v,
    Comparator              = comp_v,
    Comparison              = transform_comparison_chr(interv_v, comp_v),
    Outcome_Measure         = out_v,
    Statistic_Type          = stat_v,
    Outcome_Metric          = transform_outcome_metric_chr(get_safe_col_chr(qa_tb, "Outcome_Measure"), get_safe_col_chr(qa_tb, "Statistic_Type"), ee_raw_v),
    Source_Currency         = dplyr::coalesce(get_safe_col_chr(qa_tb, "Source_Currency"), "—"),
    EE_Type                 = transform_ee_label_chr(ee_raw_v),
    EE_Detail_Raw           = ee_raw_v,
    Extracted_Result        = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Result_Text")), "(blank)"),
    Reviewer_Verdict        = transform_verdict_label_chr(get_safe_col_chr(qa_tb, "CE_Code_Reviewer")),
    Auto_Verdict            = transform_verdict_label_chr(qa_tb[["CE_Algo_Fixed"]]),
    Auto_Verdict_Short      = transform_verdict_label_chr(qa_tb[["CE_Algo_Fixed"]], short_lgl = TRUE),
    CE_Why_Flagged          = qa_tb[["CE_Why_Flagged"]],
    CE_Review_Status        = qa_tb[["CE_Review_Status"]],
    Range_In_CI_lgl         = qa_tb[["Range_In_CI_lgl"]],
    Prob_Missed_lgl         = qa_tb[["Prob_Missed_lgl"]],
    Kept_CUA_Rule           = ifelse(dplyr::coalesce(qa_tb[[".keep_ee_lgl"]], TRUE), "Kept", "Omitted (QALY kept)"),
    Inferred_CUA_lgl        = dplyr::coalesce(qa_tb[[".inherited_cua"]], FALSE),
    In_Aus_Prio_Persp       = in_aus_prio_chr,
    Is_Med_Only_Interv_lgl  = qa_tb[["Is_Med_Only_Interv_lgl"]],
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
    .intv_key               = paste(
      as.character(qa_tb[["Paper_id"]]),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Final_Intervention"), "<NA>"))),
      sep = "||"
    ),
    .key_strict             = paste(
      as.character(qa_tb[["Paper_id"]]),
      dplyr::coalesce(sr_chr, "<NA>"),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Final_Intervention"), "<NA>"))),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Final_Comparator"), "<NA>"))),
      transform_horizon_safe_chr(get_safe_col_chr(qa_tb, "Time_Horizon")),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Perspective"), "<NA>"))),
      sep = "||"
    ),
    .key_relaxed            = paste(
      as.character(qa_tb[["Paper_id"]]),
      dplyr::coalesce(sr_chr, "<NA>"),
      transform_horizon_safe_chr(get_safe_col_chr(qa_tb, "Time_Horizon")),
      tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(qa_tb, "Perspective"), "<NA>"))),
      sep = "||"
    )
  ) |>
    dplyr::left_join(
      dplyr::select(src_ctx_tb, "Paper_id", ".summary_row_id", "Source_Extract"),
      by = c("Study_ID" = "Paper_id", ".summary_row_id" = ".summary_row_id")
    ) |>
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

# ---- Calculate (Overview & Tab 4 Summaries) ----

#' Calculate reviewer-facing scope summary row (8 plain-English columns)
#' @param tb Reviewer base tibble subset.
#' @param scope_1L_chr Plain-English description of this dataset view.
#' @return One-row tibble.
calculate_scope_row_tb <- function(tb, scope_1L_chr) {
  n_tot    <- nrow(tb)
  pct_fmt  <- function(n) if (n_tot > 0L) sprintf("%d (%.1f%%)", n, 100 * n / n_tot) else "0 (0.0%)"
  n_agree  <- sum(tb[["CE_Review_Status"]] == "Agreed")
  n_noci   <- sum(tb[["CE_Review_Status"]] == "Verify in paper (no CI extracted)")
  n_dis    <- sum(tb[["CE_Review_Status"]] == "Action: Check disagreement")
  n_unit_c <- sum(tb[["CE_Review_Status"]] %in% c("Action: Confirm outcome unit", "Natural-unit result (judgement call)"))
  n_other  <- n_tot - n_agree - n_noci - n_dis - n_unit_c

  dplyr::tibble(
    `Dataset View`           = scope_1L_chr,
    `Studies`                = dplyr::n_distinct(tb[["Study_ID"]]),
    `Records`                = n_tot,
    `Agreed`                 = pct_fmt(n_agree),
    `Verify (No CI)`         = pct_fmt(n_noci),
    `Disagreements`          = pct_fmt(n_dis),
    `Unit / Natural Outcome` = n_unit_c,
    `ROI / Neg / Unscored`   = n_other
  )
}

#' Calculate Reviewer x Auto Verdict confusion matrix counts
#' @param tb Reviewer base tibble subset.
#' @return Named list with `rows`, `cols`, and count matrix `mat`.
calculate_confusion_mat_ls <- function(tb) {
  v_ord  <- c("CE", "Marginally CE", "Not CE", "Uncertain", "ROI > 1 (Judgement call)", "Check with Cathy", "Not scored / blank")
  r_vals <- tb[["Reviewer_Verdict"]]
  c_vals <- tb[["Auto_Verdict_Short"]]
  r_lvls <- c(intersect(v_ord, unique(r_vals)), setdiff(sort(unique(r_vals)), v_ord))
  c_lvls <- c(intersect(v_ord, unique(c_vals)), setdiff(sort(unique(c_vals)), v_ord))
  tab    <- table(factor(r_vals, levels = r_lvls), factor(c_vals, levels = c_lvls))
  list(rows = r_lvls, cols = c_lvls, mat = unclass(tab))
}

#' Calculate side-by-side 1-per-Interv, 1-per-Comp, and All Records Review Status summary (Tab 4)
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
  n_intv <- sum(tb[["In_Interv_1perInt_lgl"]])
  n_prim <- sum(tb[["In_Primary_1perComp_lgl"]])
  n_all  <- nrow(tb)

  tb |>
    dplyr::group_by(.data$CE_Review_Status) |>
    dplyr::summarise(
      Interv_n  = sum(.data$In_Interv_1perInt_lgl),
      Primary_n = sum(.data$In_Primary_1perComp_lgl),
      All_n     = dplyr::n(),
      .groups   = "drop"
    ) |>
    dplyr::mutate(
      `1 per Interv`     = if (n_intv > 0L) sprintf("%d (%.1f%%)", .data$Interv_n,  100 * .data$Interv_n  / n_intv) else "0 (0.0%)",
      `Primary (1/Comp)` = if (n_prim > 0L) sprintf("%d (%.1f%%)", .data$Primary_n, 100 * .data$Primary_n / n_prim) else "0 (0.0%)",
      `All Records`      = if (n_all  > 0L) sprintf("%d (%.1f%%)", .data$All_n,     100 * .data$All_n     / n_all)  else "0 (0.0%)",
      .ord               = match(.data$CE_Review_Status, ord_chr),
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
    dplyr::select(`Review Status` = "CE_Review_Status", "1 per Interv", "Primary (1/Comp)", "All Records", "What Reviewers Should Do")
}

# ---- Make: Content Tables ----

#' Make unified Data Input Issues queue (Tab 2; 4-tier flags & dropped counts; study-level & med-only notes always kept)
#' @param cohort_1L_chr `"International"` or `"Australia"`.
#' @param base_tb Clean reviewer base tibble.
#' @param conv_ls Output from `make_currency_conv_ls()`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @return Sorted reviewer-facing triage tibble.
make_data_input_issues_tb <- function(cohort_1L_chr, base_tb, conv_ls, author_year_tb) {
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
      "High - Check Source", "Unsplit multi-arm label (upstream)", "5620", "Row 337",
      "Original summary reports two separate comparisons (1WS vs 1WC: AUD 61,358; 1W/1BD-S: Dominated both), but both rows carry the combined 3-arm description and 'three-arm active-comparator study' comparator—so 1/Comp and 1/Interv collapse them to one row. Active-verb 'Dominated both' is also currently read as Not CE.",
      "Known upstream parsing issue queued for library refactor; review both rows in Full Dataset (All Records) in the meantime.",
      "High - Check Source", "Unsplit comparators & scenarios (upstream)", "5458", "Row 326",
      "Original summary separates RCT (PEd vs PS) from Model (PEd vs TAU, 6 sensitivity ICERs), but all four rows carry both comparators and the six model scenarios stay concatenated in one row—so 1/Comp and 1/Interv retain only the RCT row.",
      "Known upstream parsing issue queued for library refactor; check the Model (PEd vs TAU) block in Original Summary Cell.",
      "Low - Info / Resolved", "Noisy comparator label (upstream)", "5389", "Row 155",
      "Comparator text lists both (1) TAU and (2) PSHE even though the reported result is CBT vs usual PSHE. No analytical impact: 1/Comp and 1/Interv correctly retain the QALY result (AUD 549,926; Not CE).",
      "No reviewer action needed; comparator label cleanup queued for upstream library refactor.",
      "Original summary separates 'Partial societal' (Dominant) from 'Societal' (AUD 1.48M / AUD 1.11M), but all four rows read 'Societal'. Also verify why 'cost per QALY gained: AUD 1,480,075' carries reviewer verdict 'CE' and clarify CWLY.",
      "Confirm perspective wording, the AUD 1,480,075 CE verdict in the paper, and whether CWLY is a utility measure.",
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
      Author_Year         = vapply(ctx_res, `[[`, character(1L), "ay"),
      Comparison          = ifelse(.data$Ref_Code == "Citation", "Whole study (citation)", vapply(ctx_res, `[[`, character(1L), "comp")),
      Perspective         = ifelse(.data$Ref_Code == "Citation", "All", vapply(ctx_res, `[[`, character(1L), "persp")),
      Time_Horizon        = ifelse(.data$Ref_Code == "Citation", "All", vapply(ctx_res, `[[`, character(1L), "hor")),
      Extracted_Result    = "See study rows / summary cell ->",
      Reviewer_Verdict    = "—",
      Auto_Verdict        = "—",
      Source_Extract      = vapply(ctx_res, `[[`, character(1L), "ext"),
      N_Dropped_Tier0_int = NA_integer_,
      N_Dropped_Tier1_int = NA_integer_,
      N_Dropped_Tier2_int = NA_integer_,
      Interv_View_Lbl     = "Yes",
      Primary_View_Lbl    = "Yes",
      Priority_View_Lbl   = "Yes",
      Record_Tier_Key     = "T0_INTERVENTION T1_PRIMARY T2_PRIORITY T3_ALL",
      Origin              = "Logged Review Note"
    )

  has_comp_hi_med <- nrow(conv_ls$comp_display_tb) > 0L && "Check Status" %in% names(conv_ls$comp_display_tb)
  comp_hi_med <- if (has_comp_hi_med) {
    dplyr::filter(conv_ls$comp_display_tb, .data$`Check Status` %in% c("High - Sheet Mismatch", "Medium - Minor Diff", "Medium - Check Values"))
  } else {
    dplyr::tibble()
  }
  comp_issues_tb <- if (nrow(comp_hi_med) > 0L) {
    dplyr::tibble(
      Priority            = ifelse(comp_hi_med$`Check Status` == "High - Sheet Mismatch", "High - Check Source", "Medium - Review"),
      Issue_Type          = ifelse(comp_hi_med$`Check Status` == "High - Sheet Mismatch", "Summary vs. Extended mismatch", "Summary vs. Extended minor diff"),
      Author_Year         = comp_hi_med$`Author / Year`,
      Study_ID            = comp_hi_med$`Study ID`,
      Comparison          = comp_hi_med$`Comparison (Intervention vs. Comparator)`,
      Perspective         = comp_hi_med$Perspective,
      Time_Horizon        = comp_hi_med$`Time Horizon`,
      Extracted_Result    = paste0("Summary: ", comp_hi_med$`Summary Sheet Value`, " | Extended implied: ", comp_hi_med$`Extended Implied (Src Yr)`),
      Reviewer_Verdict    = "—",
      Auto_Verdict        = "—",
      What_We_Noticed     = comp_hi_med$`Plain Explanation`,
      Suggested_Action    = "Check this specific comparison's ICER and incremental cost/outcome in the paper (Summary vs. Extended sheets disagree).",
      Source_Extract      = comp_hi_med$`Original Summary Cell`,
      N_Dropped_Tier0_int = comp_hi_med$`Dropped (1/Interv)`,
      N_Dropped_Tier1_int = comp_hi_med$`Dropped (1/Comp)`,
      N_Dropped_Tier2_int = comp_hi_med$`Dropped (Priority)`,
      Interv_View_Lbl     = comp_hi_med$`Primary (1/Interv)`,
      Primary_View_Lbl    = comp_hi_med$`Primary (1/Comp)`,
      Priority_View_Lbl   = comp_hi_med$`Priority Set`,
      Record_Tier_Key     = comp_hi_med$Record_Tier_Key,
      Ref_Code            = comp_hi_med$`Sheet Row`,
      Origin              = "Summary vs. Extended"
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
      Author_Year         = idx_flagged$`Author / Year`,
      Study_ID            = idx_flagged$`Study ID`,
      Comparison          = "Whole study (currency/price-year index)",
      Perspective         = paste0(idx_flagged$Country, " (", idx_flagged$`Currency (Src)`, " ", idx_flagged$`Price Year`, ")"),
      Time_Horizon        = "All",
      Extracted_Result    = "See Tab 3B (Study-Level Index) ->",
      Reviewer_Verdict    = "—",
      Auto_Verdict        = "—",
      What_We_Noticed     = idx_flagged$`Index Summary`,
      Suggested_Action    = dplyr::case_when(
        idx_flagged$`Index Status` == "High - Missing Index" ~ "Confirm official PPP/CPI series on Tab 3B.",
        grepl("^Medium", idx_flagged$`Index Status`)         ~ "Review projected or empirical index on Tab 3B.",
        TRUE                                                 ~ "No urgent action needed; noted for methods transparency."
      ),
      Source_Extract      = "—",
      N_Dropped_Tier0_int = NA_integer_,
      N_Dropped_Tier1_int = NA_integer_,
      N_Dropped_Tier2_int = NA_integer_,
      Interv_View_Lbl     = "Yes",
      Primary_View_Lbl    = "Yes",
      Priority_View_Lbl   = "Yes",
      Record_Tier_Key     = "T0_INTERVENTION T1_PRIMARY T2_PRIORITY T3_ALL",
      Ref_Code            = paste0(idx_flagged$Comparisons, " row(s)"),
      Origin              = "Currency Index"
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
      .data$Is_Med_Only_Interv_lgl |
        .data$Range_In_CI_lgl |
        .data$Prob_Missed_lgl |
        .data$.hard_flip |
        .data$CE_Review_Status %in% c("Action: Check negative ICER sign", "Action: Confirm outcome unit", "Not scored (missing / not reported)") |
        .data$Inferred_CUA_lgl |
        .data$EE_Detail_Raw == "Not_Reported"
    ) |>
    dplyr::mutate(
      Priority = dplyr::case_when(
        .data$Is_Med_Only_Interv_lgl | .data$Range_In_CI_lgl | .data$Prob_Missed_lgl | .data$.hard_flip |
          .data$CE_Review_Status == "Action: Check negative ICER sign" ~ "High - Check Source",
        .data$CE_Review_Status %in% c("Action: Confirm outcome unit", "Not scored (missing / not reported)") |
          .data$Inferred_CUA_lgl ~ "Medium - Review",
        TRUE ~ "Low - Info / Resolved"
      ),
      Issue_Type = dplyr::case_when(
        .data$Is_Med_Only_Interv_lgl                                   ~ "Medication-only intervention (excluded)",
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
        .data$Is_Med_Only_Interv_lgl                                   ~ "Standalone pharmacotherapy / medication is coded as the active intervention (excluded from 1/Interv, 1/Comp, and Priority views; retained in All Records).",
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
        .data$Is_Med_Only_Interv_lgl                                   ~ "Confirm whether this row is out of scope (medication EE) or whether Intervention and Comparator labels were swapped in extraction.",
        .data$Range_In_CI_lgl                                          ~ "Confirm in the paper whether this is a sensitivity range rather than a 95% CI.",
        .data$Prob_Missed_lgl                                          ~ "Expand the Original Summary Cell to read the probability % and confirm the reviewer verdict.",
        .data$.hard_flip                                               ~ "Check the result, uncertainty, and reviewer verdict against the paper.",
        .data$CE_Review_Status == "Action: Check negative ICER sign"   ~ "Check incremental cost and outcome signs in the paper.",
        .data$CE_Review_Status == "Action: Confirm outcome unit"       ~ "Confirm the outcome unit (e.g., QALY vs. clinical score) in the paper.",
        .data$Inferred_CUA_lgl                                         ~ "Confirm this Dominant/Dominated result truly uses QALYs/DALYs.",
        TRUE                                                           ~ "Confirm against original summary cell."
      ),
      # Keep medication-only scope exclusions visible across all Tab 2 views so reviewers never miss them
      Record_Tier_Key = ifelse(
        .data$Is_Med_Only_Interv_lgl,
        "T0_INTERVENTION T1_PRIMARY T2_PRIORITY T3_ALL",
        .data$Record_Tier_Key
      ),
      Origin = ifelse(.data$Is_Med_Only_Interv_lgl, "Scope Exclusion", "Auto Check")
    ) |>
    dplyr::select(
      "Priority", "Author_Year", "Study_ID", "Comparison", "Perspective", "Time_Horizon",
      "Issue_Type", "Extracted_Result", "Reviewer_Verdict", Auto_Verdict = "Auto_Verdict_Short",
      "What_We_Noticed", "Suggested_Action", "Source_Extract",
      "N_Dropped_Tier0_int", "N_Dropped_Tier1_int", "N_Dropped_Tier2_int",
      "Interv_View_Lbl", "Primary_View_Lbl", "Priority_View_Lbl",
      "Ref_Code", "Origin", "Record_Tier_Key"
    )

  prio_ord  <- c("High - Check Source", "Medium - Review", "Low - Info / Resolved")
  orig_ord  <- c("Scope Exclusion", "Logged Review Note", "Summary vs. Extended", "Currency Index", "Auto Check")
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
    `Dropped (1/Interv)`                       = "N_Dropped_Tier0_int",
    `Dropped (1/Comp)`                         = "N_Dropped_Tier1_int",
    `Dropped (Priority)`                       = "N_Dropped_Tier2_int",
    `Primary (1/Interv)`                       = "Interv_View_Lbl",
    `Primary (1/Comp)`                         = "Primary_View_Lbl",
    `Priority Set`                             = "Priority_View_Lbl",
    `Sheet Row`                                = "Ref_Code",
    `Flag Source`                              = "Origin"
  )
}

#' Make ranked summary of remaining true disagreements for Tab 4 (1/Interv vs. 1/Comp vs. All)
#' @param base_tb Clean reviewer base tibble.
#' @return Summary tibble sorted by descending 1-per-Comparison count, then All Records count.
make_disagreement_summary_tb <- function(base_tb) {
  diff_tb <- dplyr::filter(base_tb, .data$CE_Review_Status == "Action: Check disagreement")
  if (nrow(diff_tb) == 0L) return(dplyr::tibble())
  n_prim_dis <- sum(diff_tb$In_Primary_1perComp_lgl)
  n_all_dis  <- nrow(diff_tb)

  diff_tb |>
    dplyr::group_by(
      `Reviewer Verdict` = .data$Reviewer_Verdict,
      `Auto Verdict`     = .data$Auto_Verdict_Short,
      `Metric Type`      = .data$EE_Type
    ) |>
    dplyr::summarise(
      `1 per Interv`     = sum(.data$In_Interv_1perInt_lgl),
      `Primary (1/Comp)` = sum(.data$In_Primary_1perComp_lgl),
      `All Records`      = dplyr::n(),
      .groups            = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(.data$`Primary (1/Comp)`), dplyr::desc(.data$`All Records`)) |>
    dplyr::mutate(
      `Share (1/Comp)` = if (n_prim_dis > 0L) sprintf("%.1f%%", 100 * .data$`Primary (1/Comp)` / n_prim_dis) else "0.0%",
      `Share (All)`    = sprintf("%.1f%%", 100 * .data$`All Records` / n_all_dis)
    )
}

#' Make comparison-level CE review table for Tab 4 (with 4-tier flags & dropped counts)
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `AUS Priority Persp.` column (Australia).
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
    `Dropped (1/Interv)`                       = df[["N_Dropped_Tier0_int"]],
    `Dropped (1/Comp)`                         = df[["N_Dropped_Tier1_int"]],
    `Dropped (Priority)`                       = df[["N_Dropped_Tier2_int"]],
    `Primary (1/Interv)`                       = df[["Interv_View_Lbl"]],
    `Primary (1/Comp)`                         = df[["Primary_View_Lbl"]],
    `Priority Set`                             = df[["Priority_View_Lbl"]],
    `Currency (Src)`                           = df[["Source_Currency"]],
    `Summary vs. Ext.`                         = df[["Row_Check_Status"]],
    `Sheet Row`                                = df[["Ref_Code"]],
    Record_Tier_Key                            = df[["Record_Tier_Key"]]
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `AUS Priority Persp.` = df[["In_Aus_Prio_Persp"]], .after = "Perspective")
  }
  out_tb
}

#' Make Overlapping Metrics table (Tab 5A) showing omitted rows next to kept QALY comparisons
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `AUS Priority Persp.` column (Australia).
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
    out_tb <- dplyr::mutate(out_tb, `AUS Priority Persp.` = ov_tb[["In_Aus_Prio_Persp"]], .after = "Perspective")
  }
  out_tb
}

#' Make Tab 5B audit table of comparisons dropped by 1-per-Intervention or medication-only rules
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `AUS Priority Persp.` column (Australia).
#' @return Audit tibble pairing each dropped/excluded comparison with the kept record for that intervention.
make_interv_dropped_tb <- function(base_tb, show_priority_col_lgl = FALSE) {
  kept_by_intv <- base_tb |>
    dplyr::filter(.data$In_Interv_1perInt_lgl) |>
    dplyr::group_by(.data$.intv_key) |>
    dplyr::summarise(
      kept_intv_txt = paste0(
        "vs. ", dplyr::first(.data$Comparator),
        " (", dplyr::first(.data$Perspective), ", ", dplyr::first(.data$Time_Horizon), "): ",
        dplyr::first(.data$Outcome_Metric), " — ", dplyr::first(.data$Extracted_Result),
        " [", dplyr::first(.data$Reviewer_Verdict), "]"
      ),
      .groups = "drop"
    )

  act_ord <- c(
    "Excluded: medication-only intervention (out of scope)",
    "Dropped: active head-to-head comparator",
    "Dropped: secondary to TAU / Standard care",
    "Dropped: secondary to Waitlist / No treatment",
    "Dropped: more complex combination comparator",
    "Dropped: psychotherapy comparator vs. pharmacotherapy",
    "Dropped: secondary comparator (tier hierarchy)",
    "Kept (head-to-head comparator only)"
  )

  dr_tb <- base_tb |>
    dplyr::filter(
      !.data$Drop_Reason_Tier0 %in% c(
        "Kept",
        "Dropped: alternate horizon/perspective/metric (same comparator)"
      )
    ) |>
    dplyr::left_join(kept_by_intv, by = ".intv_key") |>
    dplyr::mutate(
      Kept_Display = dplyr::case_when(
        .data$Is_Med_Only_Interv_lgl                                ~ "None — entire intervention excluded (medication-only)",
        .data$Drop_Reason_Tier0 == "Kept (head-to-head comparator only)" ~ "Kept itself (only head-to-head comparator available in this study)",
        !is.na(.data$kept_intv_txt)                                 ~ .data$kept_intv_txt,
        TRUE                                                        ~ "See study rows in Full Dataset tab"
      ),
      .aord = match(.data$Drop_Reason_Tier0, act_ord)
    ) |>
    dplyr::arrange(.data$.aord, .data$Author_Year, .data$Intervention, .data$Comparator, .data$Ref_Code)

  if (nrow(dr_tb) == 0L) return(dplyr::tibble())

  out_tb <- dplyr::tibble(
    `Selection Action`                        = dr_tb[["Drop_Reason_Tier0"]],
    `Author / Year`                           = dr_tb[["Author_Year"]],
    `Study ID`                                = dr_tb[["Study_ID"]],
    `Intervention`                            = dr_tb[["Intervention"]],
    `Dropped / Flagged Comparator`            = dr_tb[["Comparator"]],
    `Perspective`                             = dr_tb[["Perspective"]],
    `Time Horizon`                            = dr_tb[["Time_Horizon"]],
    `Outcome & Metric`                        = dr_tb[["Outcome_Metric"]],
    `Extracted Result`                        = dr_tb[["Extracted_Result"]],
    `Reviewer Verdict`                        = dr_tb[["Reviewer_Verdict"]],
    `Auto Verdict`                            = dr_tb[["Auto_Verdict_Short"]],
    `Kept Comparison for This Intervention`   = dr_tb[["Kept_Display"]],
    `Primary (1/Comp)`                        = dr_tb[["Primary_View_Lbl"]],
    `Sheet Row`                               = dr_tb[["Ref_Code"]]
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `AUS Priority Persp.` = dr_tb[["In_Aus_Prio_Persp"]], .after = "Perspective")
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

#' Make Australia fixes-already-made table (recovered rows, full comparison context)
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
    `Plain Explanation`                        = "Previously dropped by an overly strict cross-check rule; restored into the locked dataset (see Tab 3A for the specific row-level Summary vs. Extended check).",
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

#' Make one-row-per-study index table for Tab 7 (Author / Year first; clickable drill-down in DT)
#' @param base_tb Clean reviewer base tibble.
#' @param issues_tb Data input issues tibble.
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
      `1 per Interv`        = sum(.data$In_Interv_1perInt_lgl),
      `Primary (1/Comp)`    = sum(.data$In_Primary_1perComp_lgl),
      `All Records`         = dplyr::n(),
      `Med-Only Excl.`      = sum(.data$Is_Med_Only_Interv_lgl),
      `Perspectives`        = paste(sort(unique(.data$Perspective)), collapse = ", "),
      `Currency (Src)`      = paste(sort(unique(.data$Source_Currency)), collapse = ", "),
      `Index Status`        = dplyr::first(.data$Index_Status),
      `Sheet Mismatches`    = sum(.data$Row_Check_Status %in% c("High - Sheet Mismatch", "Medium - Minor Diff", "Medium - Check Values")),
      `Agreed`              = sum(.data$CE_Review_Status == "Agreed"),
      `Verify (No CI)`      = sum(.data$CE_Review_Status == "Verify in paper (no CI extracted)"),
      `Disagreements`       = sum(.data$CE_Review_Status == "Action: Check disagreement"),
      `Unit / Natural`      = sum(.data$CE_Review_Status %in% c("Action: Confirm outcome unit", "Natural-unit result (judgement call)")),
      `Read Warnings`       = sum(.data$Range_In_CI_lgl | .data$Prob_Missed_lgl),
      `Omitted (QALY Kept)` = sum(.data$Kept_CUA_Rule != "Kept"),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      `Manual Note` = ifelse(.data$Study_ID %in% manual_ids, "Yes", "No"),
      .io           = match(.data$`Index Status`, idx_ord)
    ) |>
    dplyr::rename(`Author / Year` = "Author_Year", `Study ID` = "Study_ID") |>
    dplyr::arrange(
      dplyr::desc(.data$`Med-Only Excl.` > 0L),
      dplyr::desc(.data$`Manual Note` == "Yes"),
      dplyr::desc(.data$`Sheet Mismatches`),
      .data$.io,
      dplyr::desc(.data$`Read Warnings`),
      dplyr::desc(.data$`Disagreements`),
      .data$`Author / Year`
    ) |>
    dplyr::select(-".io")
}

#' Make clean reviewer-facing Full Dataset table for Tab 8 (with 4-tier flags & dropped counts)
#' @param base_tb Clean reviewer base tibble.
#' @param show_priority_col_lgl Logical; include `AUS Priority Persp.` filter column.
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
    `Dropped (1/Interv)`    = base_tb[["N_Dropped_Tier0_int"]],
    `Dropped (1/Comp)`      = base_tb[["N_Dropped_Tier1_int"]],
    `Dropped (Priority)`    = base_tb[["N_Dropped_Tier2_int"]],
    `Primary (1/Interv)`    = base_tb[["Interv_View_Lbl"]],
    `Primary (1/Comp)`      = base_tb[["Primary_View_Lbl"]],
    `Priority Set`          = base_tb[["Priority_View_Lbl"]],
    `Interv. Rule Status`   = base_tb[["Drop_Reason_Tier0"]],
    `Currency (Src)`        = base_tb[["Source_Currency"]],
    `Summary vs. Ext.`      = base_tb[["Row_Check_Status"]],
    `Index Status`          = base_tb[["Index_Status"]],
    `Duplicate Check`       = base_tb[["Kept_CUA_Rule"]],
    `Sheet Row`             = base_tb[["Ref_Code"]],
    Record_Tier_Key         = base_tb[["Record_Tier_Key"]]
  )
  if (show_priority_col_lgl) {
    out_tb <- dplyr::mutate(out_tb, `AUS Priority Persp.` = base_tb[["In_Aus_Prio_Persp"]], .after = "Perspective")
  }
  out_tb
}
# ---- Make: Reviewer UI Components (Tooltips, Cards, Heatmaps, Filter Bars, DT) ----

#' Make plain-English hover tooltips for table column headers
#' @return Named list mapping exact column header labels to plain-English explanations.
make_header_tips_ls <- function() {
  list(
    `Author / Year`                            = "First author and publication year for the study.",
    `Study ID`                                 = "Unique numeric identifier assigned to the paper across the review sheets.",
    `Priority`                                 = "Review urgency: High items need source verification; Medium items merit review; Low items are informational or resolved.",
    `Issue`                                    = "Short category describing the data-input check, scope exclusion, or discrepancy detected.",
    `Flag Source`                              = "Where this check came from: Scope Exclusion, Logged Review Note, Summary vs. Extended sheet check, Currency Index audit, or Auto Check.",
    `Comparison (Intervention vs. Comparator)` = "Intervention arm compared against the comparator arm for this specific result row.",
    `Intervention`                             = "Active intervention arm evaluated in this row.",
    `Comparator`                               = "Control or comparator arm against which the intervention is evaluated.",
    `Dropped / Flagged Comparator`             = "Comparator arm dropped by the 1-per-Intervention rule (or flagged as head-to-head only / medication-only).",
    `Perspective`                              = "Economic perspective of the analysis (e.g., Healthcare, Payer, Societal).",
    `AUS Priority Persp.`                      = "Whether this row belongs to Australia's primary priority-perspective dataset (Yes) or an additional perspective (No).",
    `Time Horizon`                             = "Duration over which costs and health outcomes were evaluated.",
    `Outcome & Metric`                         = "Health outcome unit and economic summary statistic (e.g., QALY (ICER), INMB, ROI).",
    `Outcome`                                  = "Health outcome unit reported for this comparison.",
    `Metric Type`                              = "Plain-English grouping of the economic evaluation metric (QALY/DALY CUA, Clinical CEA, Net Benefit, ROI/BCR).",
    `Extracted Result`                         = "Cleaned numeric/text cost-effectiveness finding extracted into the dataset.",
    `Reviewer Verdict`                         = "Cost-effectiveness classification entered by the human review team.",
    `Auto Verdict`                             = "Rules-based classification derived from Tables A-D using AUD 64,000 and AUD 96,000 thresholds and 60% probability cut-off.",
    `Review Status`                            = "Agreement status between Reviewer Verdict and Auto Verdict (Agreed, Verify no CI, Action: Check disagreement, etc.).",
    `Why It Was Flagged`                       = "Plain-English explanation of how the automated rules scored this row and what to check in the paper.",
    `What We Noticed`                          = "Specific anomaly, mismatch, or scope rule that triggered this flag.",
    `Suggested Action`                         = "Concrete next step for the reviewer when checking the source spreadsheet or paper.",
    `Original Summary Cell`                    = "Raw text from the original extraction Summary sheet (click 'View original text' to expand; full text included in Search and Excel).",
    `Dropped (1/Interv)`                       = "Number of alternate rows for this same Study x Intervention dropped when collapsing to the '1 per Intervention' view.",
    `Dropped (1/Comp)`                         = "Number of alternate rows for this same Study x Intervention x Comparator dropped when collapsing to '1 per Comparison'.",
    `Dropped (Priority)`                       = "Number of overlapping INMB/CBA/ROI rows dropped for this same Study x Comparison x Horizon x Perspective in the Priority view.",
    `Primary (1/Interv)`                       = "Yes if this row is selected in the '1 per Intervention' view (1 best comparison per Study x Intervention; excludes medication-only interventions).",
    `Primary (1/Comp)`                         = "Yes if this row is selected in the '1 per Comparison' view (1 best record per Study x Intervention x Comparator).",
    `Priority Set`                             = "Yes if this row is retained in the 'Priority: ICER over INMB/CBA' view.",
    `Selection Action`                         = "Why this comparison was excluded (medication-only intervention), dropped under the comparator hierarchy, or flagged as head-to-head only.",
    `Kept Comparison for This Intervention`    = "The comparison retained in the '1 per Intervention' view for this same Study x Intervention.",
    `Interv. Rule Status`                      = "Outcome of the 1-per-Intervention and medication-scope selection rule for this row.",
    `Currency (Src)`                           = "Original currency reported by the study before conversion to 2024 AUD.",
    `Currency / Yr`                            = "Source currency and price year recorded for the study.",
    `Price Year`                               = "Original cost price year reported by the study.",
    `Summary vs. Ext.`                         = "Comparison-level cross-check between the Summary sheet ICER/cost and the Extended sheet cost/outcome.",
    `Check Status`                             = "Comparison-level Summary vs. Extended cross-check severity.",
    `Index Status`                             = "Study-level health of the official PPP/CPI conversion index (separate from row-level sheet mismatches).",
    `Row Mismatches`                           = "Count of comparison-level High (H) and Medium (M) Summary vs. Extended sheet mismatches within this study.",
    `Summary Sheet Value`                      = "Original cost-effectiveness figure extracted from the Summary sheet.",
    `Extended Cost (2024 AUD)`                 = "Incremental cost from the Extended sheet converted to 2024 AUD.",
    `Extended Outcome`                         = "Incremental health outcome from the Extended sheet.",
    `Extended Implied (Src Yr)`                = "Implied ICER back-calculated from Extended sheet incremental cost / outcome in source currency-year units.",
    `Implied Ratio`                            = "Conversion multiplier implied by comparing Summary sheet values against Extended sheet values.",
    `Official Index`                           = "Official PPP/CPI health conversion factor from source currency/year to 2024 AUD.",
    `Rel. Diff`                                = "Relative percentage difference between the reviewer-implied ratio and the official PPP/CPI conversion factor.",
    `Plain Explanation`                        = "Plain-English summary of why this row or study was flagged or updated.",
    `Duplicate Action`                         = "Whether an overlapping non-QALY metric was omitted because a QALY row was kept for the same comparison.",
    `Duplicate Check`                          = "Whether this row is kept or omitted under the QALY-over-overlapping-metric rule.",
    `Kept Result in Same Comparison`           = "The QALY result retained alongside this omitted overlapping metric.",
    `1 per Interv`                             = "Count of rows retained for this study in the '1 per Intervention' view.",
    `Med-Only Excl.`                           = "Count of rows in this study excluded from analytical tiers because standalone pharmacotherapy/medication was coded as the intervention.",
    `Sheet Row`                                = "Exact row reference in the source extraction workbook for fast look-up."
  )
}

#' Make responsive KPI card grid HTML
#' @param cards_ls List of card lists, each with `value`, `label`, optional `sub`, `tone`, and `tab`.
#' @return `knitr::asis_output` HTML block.
make_kpi_grid_html <- function(cards_ls) {
  esc <- htmltools::htmlEscape
  items_chr <- vapply(cards_ls, function(cd) {
    tone <- if (!is.null(cd[["tone"]])) cd[["tone"]] else "neutral"
    sub  <- if (!is.null(cd[["sub"]]) && nzchar(cd[["sub"]])) {
      sprintf('<div class="kpi-sub">%s</div>', esc(cd[["sub"]]))
    } else {
      ""
    }
    has_tab  <- !is.null(cd[["tab"]]) && nzchar(cd[["tab"]])
    cls      <- paste0("kpi-card kpi-", tone, if (has_tab) " kpi-link" else "")
    onclick  <- if (has_tab) sprintf(' onclick="goTab(\'%s\')" title="Jump to section %s"', esc(cd[["tab"]]), esc(cd[["tab"]])) else ""
    sprintf(
      '<div class="%s"%s><div class="kpi-val">%s</div><div class="kpi-lbl">%s</div>%s</div>',
      cls, onclick, esc(as.character(cd[["value"]])), esc(as.character(cd[["label"]])), sub
    )
  }, character(1L))
  knitr::asis_output(paste0('<div class="kpi-grid">', paste(items_chr, collapse = "\n"), '</div>'))
}

#' Make styled reviewer callout HTML
#' @param title_1L_chr Callout heading.
#' @param body_html_1L_chr Trusted HTML body text.
#' @param tone_1L_chr Visual tone (`"info"`, `"warn"`, `"danger"`, `"ok"`).
#' @return `knitr::asis_output` HTML block.
make_callout_html <- function(title_1L_chr, body_html_1L_chr, tone_1L_chr = "info") {
  knitr::asis_output(sprintf(
    '<div class="rev-callout rev-callout-%s"><div class="rev-callout-title">%s</div><div class="rev-callout-body">%s</div></div>',
    htmltools::htmlEscape(tone_1L_chr),
    htmltools::htmlEscape(title_1L_chr),
    body_html_1L_chr
  ))
}

#' Make HTML confusion matrix heatmap table wrapped in a switchable panel
#' @param cm_ls Output from `calculate_confusion_mat_ls()`.
#' @param heading_1L_chr Panel heading text.
#' @param panel_id_1L_chr Unique DOM id for the panel.
#' @param hidden_1L_lgl Logical; whether panel starts hidden.
#' @return `knitr::asis_output` HTML block.
make_confusion_heatmap_html <- function(cm_ls, heading_1L_chr, panel_id_1L_chr, hidden_1L_lgl = FALSE) {
  esc <- htmltools::htmlEscape
  mat <- cm_ls[["mat"]]
  r_nms <- cm_ls[["rows"]]
  c_nms <- cm_ls[["cols"]]
  disp_style <- if (isTRUE(hidden_1L_lgl)) "display:none;" else "display:block;"

  if (length(r_nms) == 0L || length(c_nms) == 0L || sum(mat) == 0L) {
    return(knitr::asis_output(sprintf(
      '<div class="cm-panel" id="%s" style="%s"><p class="cm-empty">No records in this view.</p></div>',
      esc(panel_id_1L_chr), disp_style
    )))
  }

  max_off <- max(c(1, as.numeric(mat)))
  hdr_cells <- paste0(
    '<th class="cm-corner">Reviewer \\ Auto</th>',
    paste(sprintf('<th>%s</th>', esc(c_nms)), collapse = ""),
    '<th class="cm-tot-hdr">Total</th>'
  )

  body_rows <- vapply(seq_along(r_nms), function(i) {
    rn <- r_nms[i]
    row_tot <- sum(mat[i, ])
    tds <- vapply(seq_along(c_nms), function(j) {
      cn  <- c_nms[j]
      val <- as.integer(mat[i, j])
      is_diag <- identical(rn, cn)
      if (val == 0L) {
        return('<td class="cm-zero">0</td>')
      }
      alpha <- round(0.14 + 0.48 * sqrt(val / max_off), 2L)
      bg <- if (is_diag) {
        sprintf("rgba(22, 163, 74, %.2f)", alpha)
      } else if ((rn == "CE" && cn == "Not CE") || (rn == "Not CE" && cn == "CE")) {
        sprintf("rgba(220, 38, 38, %.2f)", min(0.75, alpha + 0.12))
      } else {
        sprintf("rgba(217, 119, 6, %.2f)", alpha)
      }
      cls <- if (is_diag) "cm-diag" else "cm-off"
      sprintf('<td class="%s" style="background:%s;">%d</td>', cls, bg, val)
    }, character(1L))
    sprintf(
      '<tr><th class="cm-row-hdr">%s</th>%s<td class="cm-tot">%d</td></tr>',
      esc(rn), paste(tds, collapse = ""), as.integer(row_tot)
    )
  }, character(1L))

  col_tots <- colSums(mat)
  foot_tds <- paste(sprintf('<td class="cm-tot">%d</td>', as.integer(col_tots)), collapse = "")
  foot_row <- sprintf(
    '<tr class="cm-foot-row"><th class="cm-row-hdr">Total</th>%s<td class="cm-grand-tot">%d</td></tr>',
    foot_tds, as.integer(sum(mat))
  )

  html_1L <- paste0(
    sprintf('<div class="cm-panel" id="%s" style="%s">', esc(panel_id_1L_chr), disp_style),
    sprintf('<div class="cm-heading">%s</div>', esc(heading_1L_chr)),
    '<div class="cm-scroll"><table class="cm-table">',
    '<thead><tr>', hdr_cells, '</tr></thead>',
    '<tbody>', paste(body_rows, collapse = "\n"), foot_row, '</tbody>',
    '</table></div></div>'
  )
  knitr::asis_output(html_1L)
}

#' Make Confusion Matrix view switcher pill bar for Tab 1 (Overview)
#' @param panels_ls List of lists, each with `id`, `label`, and `active` (logical).
#' @return `knitr::asis_output` HTML block.
make_cm_switcher_html <- function(panels_ls) {
  esc <- htmltools::htmlEscape
  btns <- vapply(panels_ls, function(p) {
    cls <- if (isTRUE(p[["active"]])) "qf-btn qf-active" else "qf-btn"
    sprintf(
      '<button type="button" class="%s" onclick="switchCmPanel(\'%s\', this)">%s</button>',
      cls, esc(p[["id"]]), esc(p[["label"]])
    )
  }, character(1L))
  knitr::asis_output(paste0(
    '<div class="qf-bar"><span class="qf-label">Matrix view:</span>',
    paste(btns, collapse = ""),
    '</div>'
  ))
}

#' Make 4-tier Record-set filter bar + Reset button above comparison tables
#' @param wrap_id_1L_chr DOM id of the `.dt-wrap` container.
#' @param n_interv_1L_int Count in `1 per Intervention` tier.
#' @param n_primary_1L_int Count in `1 per Comparison` tier.
#' @param n_priority_1L_int Count in `Priority: ICER over INMB/CBA` tier.
#' @param n_all_1L_int Count in `All Records`.
#' @param default_tier_1L_chr Active default tier (`"primary"`, `"interv"`, `"priority"`, or `"all"`).
#' @return `knitr::asis_output` HTML block.
make_tier_filter_bar_html <- function(wrap_id_1L_chr,
                                      n_interv_1L_int,
                                      n_primary_1L_int,
                                      n_priority_1L_int,
                                      n_all_1L_int,
                                      default_tier_1L_chr = "primary") {
  esc <- htmltools::htmlEscape
  tiers <- list(
    list(key = "interv",   tok = "T0_INTERVENTION", lbl = sprintf("1 per Intervention (%d)", n_interv_1L_int)),
    list(key = "primary",  tok = "T1_PRIMARY",      lbl = sprintf("1 per Comparison (%d)", n_primary_1L_int)),
    list(key = "priority", tok = "T2_PRIORITY",     lbl = sprintf("Priority: ICER over INMB/CBA (%d)", n_priority_1L_int)),
    list(key = "all",      tok = "",                lbl = sprintf("All Records (%d)", n_all_1L_int))
  )
  btns <- vapply(tiers, function(tr) {
    act <- identical(tr[["key"]], default_tier_1L_chr)
    cls <- paste("qf-btn qf-tier", if (act) "qf-active" else "")
    sprintf(
      '<button type="button" class="%s" data-tier="%s" onclick="filterByClass(\'%s\', \'tier-col\', \'%s\', this)">%s</button>',
      trimws(cls), esc(tr[["key"]]), esc(wrap_id_1L_chr), esc(tr[["tok"]]), esc(tr[["lbl"]])
    )
  }, character(1L))
  reset_btn <- sprintf(
    '<button type="button" class="qf-reset" onclick="resetTableFilters(\'%s\', \'%s\')" title="Clear all search boxes, column filters, and quick-filter pills">Reset filters</button>',
    esc(wrap_id_1L_chr), esc(default_tier_1L_chr)
  )
  knitr::asis_output(paste0(
    sprintf('<div class="qf-bar qf-tier-bar" data-dt="%s">', esc(wrap_id_1L_chr)),
    '<span class="qf-label">Record set:</span>',
    paste(btns, collapse = ""),
    reset_btn,
    '</div>'
  ))
}

#' Make composable Quick Filter pill bar targeting a column CSS class
#' @param wrap_id_1L_chr DOM id of the `.dt-wrap` container.
#' @param col_class_1L_chr CSS class assigned to the target column in `make_reviewer_dt()`.
#' @param label_1L_chr Bar prefix label (e.g., `"Quick filter:"`).
#' @param pills_ls List of lists, each with `label` and `pattern` (regex string; `""` clears filter).
#' @param show_reset_lgl Logical; append a Reset button when no tier bar is present above this table.
#' @return `knitr::asis_output` HTML block.
make_quick_filter_bar_html <- function(wrap_id_1L_chr,
                                       col_class_1L_chr,
                                       label_1L_chr,
                                       pills_ls,
                                       show_reset_lgl = FALSE) {
  esc <- htmltools::htmlEscape
  btns <- vapply(seq_along(pills_ls), function(i) {
    p   <- pills_ls[[i]]
    cls <- if (i == 1L) "qf-btn qf-active" else "qf-btn"
    sprintf(
      '<button type="button" class="%s" onclick="filterByClass(\'%s\', \'%s\', \'%s\', this)">%s</button>',
      cls, esc(wrap_id_1L_chr), esc(col_class_1L_chr), esc(p[["pattern"]]), esc(p[["label"]])
    )
  }, character(1L))
  reset_btn <- if (isTRUE(show_reset_lgl)) {
    sprintf(
      '<button type="button" class="qf-reset" onclick="resetTableFilters(\'%s\', \'all\')" title="Clear all filters">Reset filters</button>',
      esc(wrap_id_1L_chr)
    )
  } else {
    ""
  }
  knitr::asis_output(paste0(
    sprintf('<div class="qf-bar qf-status-bar" data-dt="%s">', esc(wrap_id_1L_chr)),
    sprintf('<span class="qf-label">%s</span>', esc(label_1L_chr)),
    paste(btns, collapse = ""),
    reset_btn,
    '</div>'
  ))
}

#' Make interactive reviewer-friendly DataTable with badges, tooltips, collapsible extracts, and Excel/CSV export
#' @param df Tibble or data frame to display.
#' @param export_title_1L_chr Filename/title stem for Excel & CSV exports.
#' @param page_len_1L_int Default rows per page.
#' @param default_tier_1L_chr Optional initial filter on hidden `Record_Tier_Key` (`"primary"`, `"interv"`, `"priority"`, or `NULL`).
#' @param badge_cols_chr Character vector of column names rendered as colour-coded pills in browser display.
#' @param wrap_id_1L_chr Optional DOM id wrapping the DataTable for quick-filter buttons and drill-down.
#' @param study_drill_lgl Logical; turn `Author / Year` into a clickable jump link to Tab 8 filtered to that study.
#' @param compact_lgl Logical; use compact styling without top column filters (for small summary tables).
#' @return `htmltools::div` containing a `DT::datatable` widget (or an empty-state callout).
make_reviewer_dt <- function(df,
                             export_title_1L_chr = "Review_Export",
                             page_len_1L_int     = 25L,
                             default_tier_1L_chr = NULL,
                             badge_cols_chr      = NULL,
                             wrap_id_1L_chr      = NULL,
                             study_drill_lgl     = FALSE,
                             compact_lgl         = FALSE) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) {
    return(htmltools::div(
      class = "rev-empty",
      "No rows to display in this section."
    ))
  }

  col_nms <- names(df)
  n_cols  <- length(col_nms)
  idx0    <- function(nm) which(col_nms == nm) - 1L

  # Assign semantic CSS classes for JS filterByClass() / jumpToStudy()
  class_map <- c(
    `Record_Tier_Key`  = "tier-col",
    `Study ID`         = "study-id-col",
    `Priority`         = "prio-col",
    `Flag Source`      = "orig-col",
    `Check Status`     = "chk-col",
    `Index Status`     = "idx-col",
    `Review Status`    = "status-col",
    `Duplicate Action` = "dup-col",
    `Selection Action` = "selact-col"
  )

  col_defs <- list()
  tier_idx <- idx0("Record_Tier_Key")
  if (length(tier_idx) == 1L) {
    col_defs[[length(col_defs) + 1L]] <- list(
      targets    = tier_idx,
      visible    = FALSE,
      searchable = TRUE,
      className  = "tier-col no-colvis"
    )
  }

  for (nm in setdiff(names(class_map), "Record_Tier_Key")) {
    ci <- idx0(nm)
    if (length(ci) == 1L) {
      col_defs[[length(col_defs) + 1L]] <- list(
        targets   = ci,
        className = unname(class_map[[nm]])
      )
    }
  }

  # Status badge pill renderer (display-only; Excel/CSV export and search stay clean plain text)
  badge_render_js <- DT::JS(paste0(
    "function(data, type) {",
    "  if (type !== 'display' || data === null || data === undefined) return data;",
    "  var s = String(data).trim();",
    "  if (!s || s === '—') return s;",
    "  var low = s.toLowerCase();",
    "  var cls = 'bdg-neutral';",
    "  if (low.indexOf('high -') === 0 || low.indexOf('action: check disagreement') === 0 ||",
    "      low.indexOf('action: check negative') === 0 || low.indexOf('excluded: medication-only') === 0) {",
    "    cls = 'bdg-danger';",
    "  } else if (low.indexOf('medium -') === 0 || low.indexOf('action: confirm outcome') === 0 ||",
    "             low.indexOf('verify in paper') === 0 || low.indexOf('omitted (qaly kept)') === 0 ||",
    "             low.indexOf('dropped: active head-to-head') === 0) {",
    "    cls = 'bdg-warn';",
    "  } else if (low === 'agreed' || low.indexOf('ok -') === 0 || low === 'kept') {",
    "    cls = 'bdg-ok';",
    "  } else if (low.indexOf('low -') === 0 || low.indexOf('natural-unit') === 0 ||",
    "             low.indexOf('roi > 1') === 0 || low.indexOf('kept —') === 0 ||",
    "             low.indexOf('kept (head-to-head') === 0 || low.indexOf('dropped:') === 0 ||",
    "             low.indexOf('verdict realigned') === 0 || low.indexOf('recovered row') === 0) {",
    "    cls = 'bdg-info';",
    "  }",
    "  var esc = s.replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;');",
    "  return '<span class=\"rev-badge ' + cls + '\">' + esc + '</span>';",
    "}"
  ))

  if (!is.null(badge_cols_chr) && length(badge_cols_chr) > 0L) {
    b_idxs <- unlist(lapply(badge_cols_chr, idx0))
    b_idxs <- b_idxs[length(b_idxs) > 0L]
    if (length(b_idxs) > 0L) {
      col_defs[[length(col_defs) + 1L]] <- list(
        targets = as.list(as.integer(b_idxs)),
        render  = badge_render_js
      )
    }
  }

  # Collapsible Original Summary Cell renderer (clean plain text in Search & Excel/CSV)
  orig_idx <- idx0("Original Summary Cell")
  if (length(orig_idx) == 1L) {
    orig_render_js <- DT::JS(paste0(
      "function(data, type) {",
      "  if (type !== 'display' || data === null || data === undefined) return data;",
      "  var s = String(data).trim();",
      "  if (!s || s === '—') return '—';",
      "  var esc = s.replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;');",
      "  if (s.length <= 75 && s.indexOf('\\n') === -1) return '<span class=\"cell-short\">' + esc + '</span>';",
      "  var prev = esc.replace(/\\n+/g, ' ').slice(0, 62) + '…';",
      "  return '<details class=\"cell-details\"><summary>' + prev + '</summary><div class=\"cell-pre\">' + esc + '</div></details>';",
      "}"
    ))
    col_defs[[length(col_defs) + 1L]] <- list(
      targets = orig_idx,
      width   = "240px",
      render  = orig_render_js
    )
  }

  # Clickable Study Index drill-down (Tab 7 -> Tab 8 filtered to Study ID)
  if (isTRUE(study_drill_lgl) && all(c("Author / Year", "Study ID") %in% col_nms)) {
    ay_idx <- idx0("Author / Year")
    sid_idx <- idx0("Study ID")
    drill_render_js <- DT::JS(sprintf(
      paste0(
        "function(data, type, row) {",
        "  if (type !== 'display' || data === null || data === undefined) return data;",
        "  var sid = String(row[%d] || '').replace(/'/g, '');",
        "  var esc = String(data).replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;');",
        "  return '<a href=\"#\" class=\"study-jump\" onclick=\"jumpToStudy(\\'' + sid + '\\'); return false;\" title=\"Open all rows for this study in Full Dataset\">' + esc + '</a>';",
        "}"
      ),
      as.integer(sid_idx)
    ))
    col_defs[[length(col_defs) + 1L]] <- list(
      targets = ay_idx,
      render  = drill_render_js
    )
  }

  # Initial searchCols when default_tier_1L_chr is requested
  search_cols_ls <- NULL
  if (!is.null(default_tier_1L_chr) && length(tier_idx) == 1L) {
    tok <- switch(
      default_tier_1L_chr,
      interv   = "T0_INTERVENTION",
      primary  = "T1_PRIMARY",
      priority = "T2_PRIORITY",
      ""
    )
    if (nzchar(tok)) {
      search_cols_ls <- vector("list", n_cols)
      search_cols_ls[[tier_idx + 1L]] <- list(search = tok)
    }
  }

  # Header hover tooltips callback (JSON-encoded to avoid quote-escaping issues)
  tips_json_1L <- as.character(jsonlite::toJSON(make_header_tips_ls(), auto_unbox = TRUE))
  header_cb_js <- DT::JS(paste0(
    "function(thead) {",
    "  var tips = ", tips_json_1L, ";",
    "  jQuery(thead).find('th').each(function() {",
    "    var t = jQuery(this).text().trim();",
    "    if (tips[t]) { jQuery(this).attr('title', tips[t]).addClass('has-tip'); }",
    "  });",
    "}"
  ))

  export_cols_idx <- setdiff(seq_len(n_cols) - 1L, tier_idx)
  export_opts <- list(
    columns    = export_cols_idx,
    modifier   = list(search = "applied", order = "applied"),
    orthogonal = "export"
  )

  opts_ls <- list(
    pageLength     = if (isTRUE(compact_lgl)) max(25L, nrow(df)) else page_len_1L_int,
    lengthMenu     = list(c(15L, 25L, 50L, 100L, -1L), c("15", "25", "50", "100", "All")),
    scrollX        = TRUE,
    autoWidth      = FALSE,
    deferRender    = TRUE,
    order          = list(),
    columnDefs     = col_defs,
    headerCallback = header_cb_js
  )

  if (!is.null(search_cols_ls)) {
    opts_ls[["searchCols"]] <- search_cols_ls
  }

  if (isTRUE(compact_lgl)) {
    opts_ls[["dom"]]      <- "t"
    opts_ls[["paging"]]   <- FALSE
    opts_ls[["ordering"]] <- FALSE
    exts_chr              <- character(0)
  } else {
    opts_ls[["dom"]] <- "Blfrtip"
    opts_ls[["buttons"]] <- list(
      list(extend = "excel", text = "Export Excel (filtered)", title = export_title_1L_chr, exportOptions = export_opts),
      list(extend = "csv",   text = "Export CSV (filtered)",   title = export_title_1L_chr, exportOptions = export_opts),
      list(extend = "colvis", text = "Columns", columns = ":not(.no-colvis)")
    )
    exts_chr <- "Buttons"
  }

  widget <- DT::datatable(
    data       = df,
    rownames   = FALSE,
    filter     = if (isTRUE(compact_lgl)) "none" else "top",
    extensions = exts_chr,
    class      = "compact stripe hover row-border order-column rev-dt",
    options    = opts_ls
  )

  if (!is.null(wrap_id_1L_chr) && nzchar(wrap_id_1L_chr)) {
    htmltools::div(id = wrap_id_1L_chr, class = "dt-wrap", widget)
  } else {
    htmltools::div(class = "dt-wrap", widget)
  }
}
# ---- Make: Full Cohort Report Bundle ----

#' Count rows matching each of the 4 Record-set tiers in a display tibble
#' @param df Display tibble containing hidden `Record_Tier_Key` column.
#' @return Named integer vector with `interv`, `primary`, `priority`, and `all`.
calculate_dt_tier_counts_int <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) {
    return(c(interv = 0L, primary = 0L, priority = 0L, all = 0L))
  }
  keys <- if ("Record_Tier_Key" %in% names(df)) as.character(df[["Record_Tier_Key"]]) else rep("T0_INTERVENTION T1_PRIMARY T2_PRIORITY T3_ALL", nrow(df))
  c(
    interv   = sum(grepl("T0_INTERVENTION", keys, fixed = TRUE)),
    primary  = sum(grepl("T1_PRIMARY",      keys, fixed = TRUE)),
    priority = sum(grepl("T2_PRIORITY",     keys, fixed = TRUE)),
    all      = nrow(df)
  )
}

#' Bundle all tables, counts, KPI cards, and confusion matrices for one cohort report
#' @param cohort_1L_chr `"International"` or `"Australia"`.
#' @param cohort_ls Locked cohort list (containing `classified_tb` and `pipe_ls`).
#' @param prio_ls Optional Australia priority-perspective list (`aus_rev_prio`).
#' @param prev_obj Optional prior baseline object for Tab 6 change history.
#' @param intl_gt_high_not_ce_1L_lgl Logical; Table D Note 1 toggle for International studies.
#' @param default_tier_1L_chr Initial default Record-set filter (`"primary"` or `"interv"`).
#' @param persp_priority_chr Character vector of priority perspective order.
#' @return Named list consumed by `knit_cohort_review_html()`.
make_cohort_report_ls <- function(cohort_1L_chr,
                                  cohort_ls,
                                  prio_ls                    = NULL,
                                  prev_obj                   = NULL,
                                  intl_gt_high_not_ce_1L_lgl = TRUE,
                                  default_tier_1L_chr        = "primary",
                                  persp_priority_chr = c("Societal", "Healthcare", "Payer")) {
  is_intl_1L <- identical(cohort_1L_chr, "International")
  cl_tb      <- cohort_ls[["classified_tb"]]

  tagged_tb <- if (exists("make_ee_type_filter_ls", mode = "function")) {
    make_ee_type_filter_ls(cl_tb)[["tagged_tb"]]
  } else {
    dplyr::mutate(
      cl_tb,
      .keep_ee_lgl   = if (".keep_ee_lgl" %in% names(cl_tb)) cl_tb[[".keep_ee_lgl"]] else TRUE,
      .inherited_cua = if (".inherited_cua" %in% names(cl_tb)) cl_tb[[".inherited_cua"]] else FALSE
    )
  }

  tiered_tb <- add_record_tier_flags_tb(tagged_tb, persp_priority_chr = persp_priority_chr)
  tiered_k  <- transform_row_key_tb(tiered_tb)
  tier_lookup_tb <- dplyr::select(
    tiered_k,
    ".k", ".kd",
    "N_Dropped_Tier0_int", "N_Dropped_Tier1_int", "N_Dropped_Tier2_int",
    "Interv_View_Lbl", "Primary_View_Lbl", "Priority_View_Lbl", "Record_Tier_Key"
  )

  src_ctx_tb     <- get_source_context_tb(cohort_ls)
  author_year_tb <- get_study_author_year_tb(cl_tb, src_ctx_tb)
  conv_ls        <- make_currency_conv_ls(cohort_ls, author_year_tb, tier_lookup_tb = tier_lookup_tb)

  prio_tb <- if (!is.null(prio_ls) && is.list(prio_ls) && "classified_tb" %in% names(prio_ls)) {
    prio_ls[["classified_tb"]]
  } else {
    NULL
  }

  base_tb <- transform_reviewer_base_tb(
    tagged_tb                  = tiered_tb,
    src_ctx_tb                 = src_ctx_tb,
    author_year_tb             = author_year_tb,
    conv_ls                    = conv_ls,
    is_intl_1L                 = is_intl_1L,
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl,
    prio_tb                    = prio_tb,
    persp_priority_chr = persp_priority_chr
  )

  tb_interv   <- dplyr::filter(base_tb, .data[["In_Interv_1perInt_lgl"]])
  tb_primary  <- dplyr::filter(base_tb, .data[["In_Primary_1perComp_lgl"]])
  tb_priority <- dplyr::filter(base_tb, .data[["In_Priority_Set_lgl"]])
  tb_extra    <- if (!is_intl_1L && !is.null(prio_tb)) {
    dplyr::filter(base_tb, .data[["In_Aus_Prio_Persp"]] == "Yes", .data[["In_Primary_1perComp_lgl"]])
  } else {
    NULL
  }

  def_sfx <- function(tier_1L) if (identical(default_tier_1L_chr, tier_1L)) " (Default)" else ""

  scope_rows_ls <- list(
    calculate_scope_row_tb(tb_interv,   paste0("1 per Intervention (excludes med-only)", def_sfx("interv"))),
    calculate_scope_row_tb(tb_primary,  paste0("1 per Comparison", def_sfx("primary"))),
    calculate_scope_row_tb(tb_priority, paste0("Priority: ICER over INMB/CBA", def_sfx("priority"))),
    calculate_scope_row_tb(base_tb,     paste0("All Records (incl. med-only & secondary)", def_sfx("all")))
  )
  if (!is.null(tb_extra)) {
    scope_rows_ls[[length(scope_rows_ls) + 1L]] <- calculate_scope_row_tb(
      tb_extra, "AUS Priority Perspectives (1 per Comparison)"
    )
  }
  scope_tb <- dplyr::bind_rows(scope_rows_ls)

  issues_tb         <- make_data_input_issues_tb(cohort_1L_chr, base_tb, conv_ls, author_year_tb)
  tier_summary_tb   <- calculate_tier_summary_tb(base_tb)
  disag_summary_tb  <- make_disagreement_summary_tb(base_tb)
  ce_check_tb       <- make_ce_check_tb(base_tb, show_priority_col_lgl = !is_intl_1L)
  overlap_tb        <- make_overlap_review_tb(base_tb, show_priority_col_lgl = !is_intl_1L)
  interv_dropped_tb <- make_interv_dropped_tb(base_tb, show_priority_col_lgl = !is_intl_1L)
  changes_tb        <- if (is_intl_1L) {
    make_intl_change_history_tb(cl_tb, author_year_tb, intl_prev_obj = prev_obj, intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl)
  } else {
    make_aus_change_history_tb(if (!is.null(prio_tb)) prio_tb else cl_tb, author_year_tb, aus_def_obj = prev_obj)
  }
  study_index_tb <- make_study_index_tb(base_tb, issues_tb)
  full_tb        <- make_full_reference_tb(base_tb, show_priority_col_lgl = !is_intl_1L)

  n_studies      <- dplyr::n_distinct(base_tb[["Study_ID"]])
  n_med_excl     <- sum(base_tb[["Is_Med_Only_Interv_lgl"]])
  n_med_studies  <- dplyr::n_distinct(base_tb[["Study_ID"]][base_tb[["Is_Med_Only_Interv_lgl"]]])
  n_high_issues  <- sum(issues_tb[["Priority"]] == "High - Check Source")
  n_dis_interv   <- sum(tb_interv[["CE_Review_Status"]] == "Action: Check disagreement")
  n_dis_primary  <- sum(tb_primary[["CE_Review_Status"]] == "Action: Check disagreement")
  n_dis_all      <- sum(base_tb[["CE_Review_Status"]] == "Action: Check disagreement")
  n_dropped_5b   <- nrow(interv_dropped_tb)

  kpi_cards_ls <- list(
    list(
      value = sprintf("%d Studies", n_studies),
      label = sprintf("%d (1/Interv) | %d (1/Comp)", nrow(tb_interv), nrow(tb_primary)),
      sub   = sprintf("%d total records (%d med-only excluded)", nrow(base_tb), n_med_excl),
      tone  = "info",
      tab   = "7."
    ),
    list(
      value = sprintf("%d High", n_high_issues),
      label = "Data Input Issues",
      sub   = sprintf("%d total flagged (%d med-only rows in %d studies)", nrow(issues_tb), n_med_excl, n_med_studies),
      tone  = if (n_high_issues > 0L) "danger" else "ok",
      tab   = "2."
    ),
    list(
      value = sprintf("%d H / %d M", conv_ls[["n_row_high"]], conv_ls[["n_row_med"]]),
      label = "Summary vs. Ext. Checks",
      sub   = sprintf("Currency index: %d High / %d Med studies", conv_ls[["n_idx_high"]], conv_ls[["n_idx_med"]]),
      tone  = if (conv_ls[["n_row_high"]] > 0L || conv_ls[["n_idx_high"]] > 0L) "danger" else if (conv_ls[["n_row_med"]] > 0L || conv_ls[["n_idx_med"]] > 0L) "warn" else "ok",
      tab   = "3."
    ),
    list(
      value = sprintf("%d / %d / %d", n_dis_interv, n_dis_primary, n_dis_all),
      label = "CE Disagreements",
      sub   = "1 per Interv / 1 per Comp / All Records",
      tone  = if (n_dis_primary > 0L) "warn" else "ok",
      tab   = "4."
    ),
    list(
      value = sprintf("%d Dropped", n_dropped_5b),
      label = "1/Interv & Med-Only Audit",
      sub   = sprintf("%d overlapping metric rows on Tab 5A", nrow(overlap_tb)),
      tone  = "neutral",
      tab   = "5."
    ),
    list(
      value = sprintf("%d Logged", nrow(changes_tb)),
      label = "Fixes Already Made",
      sub   = "Locked audit trail",
      tone  = "ok",
      tab   = "6."
    )
  )

  cm_panels_meta <- list(
    list(id = "cm_interv",   label = sprintf("1 per Intervention (%d)", nrow(tb_interv)),             active = identical(default_tier_1L_chr, "interv")),
    list(id = "cm_primary",  label = sprintf("1 per Comparison (%d)", nrow(tb_primary)),              active = identical(default_tier_1L_chr, "primary")),
    list(id = "cm_priority", label = sprintf("Priority: ICER over INMB/CBA (%d)", nrow(tb_priority)), active = identical(default_tier_1L_chr, "priority")),
    list(id = "cm_all",      label = sprintf("All Records (%d)", nrow(base_tb)),                      active = identical(default_tier_1L_chr, "all"))
  )
  if (!is.null(tb_extra)) {
    cm_panels_meta[[length(cm_panels_meta) + 1L]] <- list(
      id = "cm_extra", label = sprintf("AUS Priority Perspectives (%d)", nrow(tb_extra)), active = FALSE
    )
  }

  med_excl_summary_tb <- base_tb |>
    dplyr::filter(.data[["Is_Med_Only_Interv_lgl"]]) |>
    dplyr::group_by(
      Study_ID     = .data[["Study_ID"]],
      Author_Year  = .data[["Author_Year"]],
      Intervention = .data[["Intervention"]],
      Comparator   = .data[["Comparator"]]
    ) |>
    dplyr::summarise(Rows = dplyr::n(), .groups = "drop")

  list(
    cohort_1L              = cohort_1L_chr,
    cohort_tag_1L          = if (is_intl_1L) "INTL" else "AUS",
    is_intl_1L             = is_intl_1L,
    default_tier_1L        = default_tier_1L_chr,
    n_studies              = n_studies,
    n_interv               = nrow(tb_interv),
    n_primary              = nrow(tb_primary),
    n_priority             = nrow(tb_priority),
    n_all                  = nrow(base_tb),
    n_med_excl             = n_med_excl,
    n_med_studies          = n_med_studies,
    med_excl_summary_tb    = med_excl_summary_tb,
    kpi_cards_ls           = kpi_cards_ls,
    scope_tb               = scope_tb,
    cm_panels_meta         = cm_panels_meta,
    cm_interv_ls           = calculate_confusion_mat_ls(tb_interv),
    cm_interv_heading_1L   = sprintf("1 per Intervention%s — Reviewer Verdict vs. Auto Verdict (%d records; excludes med-only interventions)", def_sfx("interv"), nrow(tb_interv)),
    cm_primary_ls          = calculate_confusion_mat_ls(tb_primary),
    cm_primary_heading_1L  = sprintf("1 per Comparison%s — Reviewer Verdict vs. Auto Verdict (%d records)", def_sfx("primary"), nrow(tb_primary)),
    cm_priority_ls         = calculate_confusion_mat_ls(tb_priority),
    cm_priority_heading_1L = sprintf("Priority: ICER over INMB/CBA%s — Reviewer Verdict vs. Auto Verdict (%d records)", def_sfx("priority"), nrow(tb_priority)),
    cm_all_ls              = calculate_confusion_mat_ls(base_tb),
    cm_all_heading_1L      = sprintf("All Records%s — Reviewer Verdict vs. Auto Verdict (%d records)", def_sfx("all"), nrow(base_tb)),
    cm_extra_ls            = if (!is.null(tb_extra)) calculate_confusion_mat_ls(tb_extra) else NULL,
    cm_extra_heading_1L    = if (!is.null(tb_extra)) sprintf("AUS Priority Perspectives (1 per Comparison) — Reviewer vs. Auto (%d records)", nrow(tb_extra)) else NULL,
    issues_tb              = issues_tb,
    issues_counts_int      = calculate_dt_tier_counts_int(issues_tb),
    conv_ls                = conv_ls,
    comp_counts_int        = calculate_dt_tier_counts_int(conv_ls[["comp_display_tb"]]),
    persp_priority_chr = persp_priority_chr,
    persp_order_lbl_1L = paste(persp_priority_chr, collapse = " > "),
    tier_summary_tb        = tier_summary_tb,
    disag_summary_tb       = disag_summary_tb,
    ce_check_tb            = ce_check_tb,
    ce_counts_int          = calculate_dt_tier_counts_int(ce_check_tb),
    overlap_tb             = overlap_tb,
    interv_dropped_tb      = interv_dropped_tb,
    changes_tb             = changes_tb,
    study_index_tb         = study_index_tb,
    full_tb                = full_tb,
    full_counts_int        = calculate_dt_tier_counts_int(full_tb)
  )
}

# ---- Make: R Markdown Template (Zero Dollar Signs) ----

#' Make self-contained R Markdown source lines for the 8-tab reviewer report
#' @param title_1L_chr Report title.
#' @param subtitle_1L_chr Report subtitle.
#' @param generated_1L_chr Formatted generation timestamp.
#' @return Character vector of `.Rmd` lines.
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
    'knitr::opts_chunk[["set"]](echo = FALSE, message = FALSE, warning = FALSE)',
    "```",
    "",
    "<style>",
    ".main-container { max-width: 1480px !important; padding: 14px 24px 48px 24px; }",
    "h1.title { font-size: 26px; font-weight: 700; color: #1e293b; margin-bottom: 4px; }",
    "h3.subtitle { font-size: 15px; font-weight: 400; color: #475569; margin-top: 0; }",
    "h4.date { font-size: 12.5px; color: #64748b; margin-bottom: 16px; }",
    "h4 { color: #1e293b; font-weight: 700; margin-top: 22px; margin-bottom: 10px; }",
    ".nav-pills { border-bottom: 1px solid #cbd5e1; padding-bottom: 10px; margin-bottom: 18px; display: flex; flex-wrap: wrap; gap: 6px; }",
    ".nav-pills > li > a { border-radius: 6px; padding: 7px 13px; font-size: 13.5px; font-weight: 600; color: #334155; background: #f1f5f9; border: 1px solid #e2e8f0; }",
    ".nav-pills > li.active > a, .nav-pills > li.active > a:focus, .nav-pills > li.active > a:hover { background: #1d4ed8; color: #ffffff; border-color: #1d4ed8; }",
    ".kpi-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(210px, 1fr)); gap: 12px; margin: 12px 0 18px 0; }",
    ".kpi-card { background: #ffffff; border: 1px solid #e2e8f0; border-left: 4px solid #64748b; border-radius: 8px; padding: 12px 14px; box-shadow: 0 1px 2px rgba(15,23,42,0.04); }",
    ".kpi-link { cursor: pointer; transition: transform 0.12s ease, box-shadow 0.12s ease; }",
    ".kpi-link:hover { transform: translateY(-2px); box-shadow: 0 4px 10px rgba(15,23,42,0.10); }",
    ".kpi-info { border-left-color: #2563eb; }",
    ".kpi-ok { border-left-color: #16a34a; }",
    ".kpi-warn { border-left-color: #d97706; }",
    ".kpi-danger { border-left-color: #dc2626; }",
    ".kpi-neutral { border-left-color: #64748b; }",
    ".kpi-val { font-size: 20px; font-weight: 700; color: #0f172a; line-height: 1.25; }",
    ".kpi-lbl { font-size: 13px; font-weight: 600; color: #334155; margin-top: 3px; }",
    ".kpi-sub { font-size: 11.5px; color: #64748b; margin-top: 4px; }",
    ".rev-callout { border-radius: 8px; padding: 12px 16px; margin: 12px 0 16px 0; border: 1px solid #cbd5e1; border-left: 4px solid #2563eb; background: #f8fafc; font-size: 13.5px; line-height: 1.5; }",
    ".rev-callout-info { border-left-color: #2563eb; background: #eff6ff; border-color: #bfdbfe; }",
    ".rev-callout-warn { border-left-color: #d97706; background: #fffbeb; border-color: #fde68a; }",
    ".rev-callout-danger { border-left-color: #dc2626; background: #fef2f2; border-color: #fecaca; }",
    ".rev-callout-ok { border-left-color: #16a34a; background: #f0fdf4; border-color: #bbf7d0; }",
    ".rev-callout-title { font-weight: 700; color: #0f172a; margin-bottom: 4px; }",
    ".rev-callout-body { color: #1e293b; }",
    ".qf-bar { display: flex; flex-wrap: wrap; align-items: center; gap: 6px; margin: 8px 0 10px 0; padding: 8px 10px; background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 7px; }",
    ".qf-label { font-size: 12.5px; font-weight: 700; color: #475569; margin-right: 4px; }",
    ".qf-btn { font-size: 12.5px; font-weight: 600; padding: 4px 10px; border-radius: 999px; border: 1px solid #cbd5e1; background: #ffffff; color: #334155; cursor: pointer; transition: all 0.12s ease; }",
    ".qf-btn:hover { background: #e2e8f0; }",
    ".qf-btn.qf-active { background: #1d4ed8; color: #ffffff; border-color: #1d4ed8; }",
    ".qf-reset { margin-left: auto; font-size: 12px; font-weight: 600; padding: 4px 10px; border-radius: 6px; border: 1px solid #cbd5e1; background: #ffffff; color: #475569; cursor: pointer; }",
    ".qf-reset:hover { background: #fee2e2; color: #991b1b; border-color: #fca5a5; }",
    ".rev-badge { display: inline-block; padding: 2px 8px; border-radius: 999px; font-size: 11.5px; font-weight: 600; white-space: nowrap; line-height: 1.4; }",
    ".bdg-danger { background: #fee2e2; color: #991b1b; border: 1px solid #fecaca; }",
    ".bdg-warn { background: #fef3c7; color: #92400e; border: 1px solid #fde68a; }",
    ".bdg-ok { background: #dcfce7; color: #166534; border: 1px solid #bbf7d0; }",
    ".bdg-info { background: #dbeafe; color: #1e40af; border: 1px solid #bfdbfe; }",
    ".bdg-neutral { background: #f1f5f9; color: #334155; border: 1px solid #cbd5e1; }",
    ".cm-panel { margin: 10px 0 18px 0; }",
    ".cm-heading { font-size: 13.5px; font-weight: 700; color: #334155; margin-bottom: 8px; }",
    ".cm-scroll { overflow-x: auto; }",
    ".cm-table { border-collapse: collapse; font-size: 12.5px; min-width: 520px; }",
    ".cm-table th, .cm-table td { border: 1px solid #cbd5e1; padding: 6px 10px; text-align: center; }",
    ".cm-table thead th { background: #f1f5f9; color: #1e293b; font-weight: 700; }",
    ".cm-row-hdr { background: #f8fafc; text-align: left !important; font-weight: 600; color: #1e293b; white-space: nowrap; }",
    ".cm-zero { color: #94a3b8; background: #ffffff; }",
    ".cm-diag, .cm-off { font-weight: 700; color: #0f172a; }",
    ".cm-tot, .cm-tot-hdr { background: #f8fafc; font-weight: 700; color: #334155; }",
    ".cm-grand-tot { background: #e2e8f0; font-weight: 800; color: #0f172a; }",
    ".dt-wrap { margin-top: 6px; margin-bottom: 20px; }",
    "table.rev-dt { font-size: 12.5px !important; }",
    "table.rev-dt thead th.has-tip { text-decoration: underline dotted #64748b; text-underline-offset: 3px; cursor: help; }",
    ".cell-details summary { cursor: pointer; color: #1d4ed8; font-size: 12px; font-weight: 600; }",
    ".cell-pre { white-space: pre-wrap; max-height: 220px; overflow-y: auto; margin-top: 6px; padding: 8px; background: #f8fafc; border: 1px solid #cbd5e1; border-radius: 5px; font-size: 11.5px; line-height: 1.4; color: #0f172a; min-width: 280px; }",
    ".study-jump { font-weight: 700; color: #1d4ed8; text-decoration: underline; }",
    ".study-jump:hover { color: #1e3a8a; }",
    ".rev-empty { padding: 14px 16px; background: #f8fafc; border: 1px dashed #cbd5e1; border-radius: 8px; color: #64748b; font-size: 13px; margin: 10px 0 18px 0; }",
    ".dt-buttons { margin-bottom: 8px; }",
    ".dt-button { font-size: 12px !important; padding: 4px 10px !important; border-radius: 5px !important; }",
    "</style>",
    "",
    "<script>",
    "function adjustVisibleDts() {",
    "  if (!window.jQuery || !jQuery.fn || !jQuery.fn.dataTable) return;",
    "  setTimeout(function() {",
    "    jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();",
    "  }, 80);",
    "}",
    "function goTab(prefix) {",
    "  var links = document.querySelectorAll('.nav-pills a, .nav-tabs a');",
    "  for (var i = 0; i < links.length; i++) {",
    "    var txt = (links[i].textContent || '').trim();",
    "    if (txt.indexOf(prefix) === 0) {",
    "      links[i].click();",
    "      window.scrollTo({ top: 0, behavior: 'smooth' });",
    "      adjustVisibleDts();",
    "      return;",
    "    }",
    "  }",
    "}",
    "function getDtApi(wrapId) {",
    "  if (!window.jQuery || !jQuery.fn || !jQuery.fn.dataTable) return null;",
    "  var bodyTbl = jQuery('#' + wrapId + ' .dataTables_scrollBody table.dataTable');",
    "  var candTbl = bodyTbl.length > 0 ? bodyTbl : jQuery('#' + wrapId + ' table.dataTable');",
    "  var el = null;",
    "  candTbl.each(function() {",
    "    if (!el && jQuery.fn.dataTable.isDataTable(this)) el = this;",
    "  });",
    "  return el ? jQuery(el).DataTable() : null;",
    "}",
    "function findColIdxByClass(api, clsName) {",
    "  var settings = api.settings()[0];",
    "  if (settings && settings.aoColumns) {",
    "    for (var i = 0; i < settings.aoColumns.length; i++) {",
    "      var col = settings.aoColumns[i];",
    "      var sc = ' ' + (col.sClass || col.className || '') + ' ' + (col.nTh ? col.nTh.className : '') + ' ';",
    "      if (sc.indexOf(' ' + clsName + ' ') !== -1) return i;",
    "    }",
    "  }",
    "  var idxs = api.columns('.' + clsName).indexes();",
    "  return idxs.length > 0 ? idxs[0] : -1;",
    "}",
    "function filterByClass(wrapId, clsName, pattern, btn) {",
    "  var api = getDtApi(wrapId);",
    "  if (!api) return;",
    "  var idx = findColIdxByClass(api, clsName);",
    "  if (idx >= 0) {",
    "    api.column(idx).search(pattern, true, false).draw();",
    "  }",
    "  if (btn && btn.parentNode) {",
    "    var sibs = btn.parentNode.querySelectorAll('.qf-btn');",
    "    for (var i = 0; i < sibs.length; i++) sibs[i].classList.remove('qf-active');",
    "    btn.classList.add('qf-active');",
    "  }",
    "}",
    "function resetTableFilters(wrapId, defaultTier) {",
    "  var api = getDtApi(wrapId);",
    "  if (!api) return;",
    "  api.search('');",
    "  api.columns().search('');",
    "  jQuery('#' + wrapId + ' thead input').val('');",
    "  jQuery('#' + wrapId + ' thead select').each(function() {",
    "    if (this.selectize) this.selectize.clear(true);",
    "  });",
    "  var tok = defaultTier === 'interv' ? 'T0_INTERVENTION' : (defaultTier === 'primary' ? 'T1_PRIMARY' : (defaultTier === 'priority' ? 'T2_PRIORITY' : ''));",
    "  var tidx = findColIdxByClass(api, 'tier-col');",
    "  if (tidx >= 0 && tok) api.column(tidx).search(tok, false, false);",
    "  api.draw();",
    "  var tBar = document.querySelector('.qf-tier-bar[data-dt=\"' + wrapId + '\"]');",
    "  if (tBar) {",
    "    var tBtns = tBar.querySelectorAll('.qf-tier');",
    "    for (var i = 0; i < tBtns.length; i++) {",
    "      tBtns[i].classList.toggle('qf-active', tBtns[i].getAttribute('data-tier') === defaultTier);",
    "    }",
    "  }",
    "  var sBars = document.querySelectorAll('.qf-status-bar[data-dt=\"' + wrapId + '\"]');",
    "  for (var b = 0; b < sBars.length; b++) {",
    "    var sBtns = sBars[b].querySelectorAll('.qf-btn');",
    "    for (var j = 0; j < sBtns.length; j++) sBtns[j].classList.toggle('qf-active', j === 0);",
    "  }",
    "}",
    "function switchCmPanel(panelId, btn) {",
    "  var panels = document.querySelectorAll('.cm-panel');",
    "  for (var i = 0; i < panels.length; i++) {",
    "    panels[i].style.display = (panels[i].id === panelId) ? 'block' : 'none';",
    "  }",
    "  if (btn && btn.parentNode) {",
    "    var sibs = btn.parentNode.querySelectorAll('.qf-btn');",
    "    for (var j = 0; j < sibs.length; j++) sibs[j].classList.remove('qf-active');",
    "    btn.classList.add('qf-active');",
    "  }",
    "}",
    "function jumpToStudy(studyId) {",
    "  goTab('8.');",
    "  setTimeout(function() {",
    "    var api = getDtApi('dt_full');",
    "    if (!api) return;",
    "    resetTableFilters('dt_full', 'all');",
    "    var sidx = findColIdxByClass(api, 'study-id-col');",
    "    if (sidx >= 0) {",
    "      var escId = jQuery.fn.dataTable.util.escapeRegex(String(studyId));",
    "      api.column(sidx).search('^' + escId + String.fromCharCode(36), true, false).draw();",
    "    }",
    "    api.columns.adjust();",
    "  }, 140);",
    "}",
    "document.addEventListener('DOMContentLoaded', function() {",
    "  if (window.jQuery) {",
    "    jQuery('a[data-toggle=\"tab\"]').on('shown.bs.tab', function() { adjustVisibleDts(); });",
    "  }",
    "});",
    "</script>",
    "",
    "## {.tabset .tabset-pills}",
    "",
    "### 1. Overview",
    "",
    "```{r kpi_cards}",
    'make_kpi_grid_html(report_ls[["kpi_cards_ls"]])',
    "```",
    "",
    "```{r overview_guide}",
    'make_callout_html(',
    '  "How to Navigate the 4 Record-Set Tiers & Scope Rules",',
    '  paste0(',
    '    "<strong>1 per Intervention</strong> selects 1 comparison per Study &times; Intervention using the comparator hierarchy ",',
    '    "(<em>TAU/Standard care &gt; Waitlist/No treatment &gt; Single-component pharmacotherapy &gt; Other monotherapy &gt; Combination comparator &gt; Active head-to-head</em>), ",',
    '    "followed by longest time horizon, <strong>", htmltools::htmlEscape(report_ls[["persp_order_lbl_1L"]]), "</strong> perspective, and CUA &gt; CBA &gt; ROI &gt; CEA. ",',
    '    "<strong>Medication-only scope exclusion:</strong> standalone pharmacotherapy/SSRI/ADM arms coded as the active intervention are excluded from ",',
    '    "<em>1 per Intervention</em>, <em>1 per Comparison</em>, and <em>Priority</em> views, retained in <em>All Records</em>, and flagged on <strong>Tab 2</strong> &amp; <strong>Tab 5B</strong>. ",',
    '    "Hover any dotted column header for a plain-English definition, or click any KPI card above to jump directly to that section."',
    '  ),',
    '  tone_1L_chr = "info"',
    ')',
    "```",
    "",
    "#### Dataset Views Compared",
    "",
    "```{r scope_table}",
    'make_reviewer_dt(report_ls[["scope_tb"]], export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Dataset_Views"), compact_lgl = TRUE)',
    "```",
    "",
    "#### Reviewer Verdict vs. Automated Rules (Tables A-D)",
    "",
    "```{r cm_switcher}",
    'make_cm_switcher_html(report_ls[["cm_panels_meta"]])',
    "```",
    "",
    "```{r cm_panels}",
    'def_t <- report_ls[["default_tier_1L"]]',
    'cm_panels_chr <- c(',
    '  as.character(make_confusion_heatmap_html(report_ls[["cm_interv_ls"]],   report_ls[["cm_interv_heading_1L"]],   panel_id_1L_chr = "cm_interv",   hidden_1L_lgl = !identical(def_t, "interv"))),',
    '  as.character(make_confusion_heatmap_html(report_ls[["cm_primary_ls"]],  report_ls[["cm_primary_heading_1L"]],  panel_id_1L_chr = "cm_primary",  hidden_1L_lgl = !identical(def_t, "primary"))),',
    '  as.character(make_confusion_heatmap_html(report_ls[["cm_priority_ls"]], report_ls[["cm_priority_heading_1L"]], panel_id_1L_chr = "cm_priority", hidden_1L_lgl = !identical(def_t, "priority"))),',
    '  as.character(make_confusion_heatmap_html(report_ls[["cm_all_ls"]],      report_ls[["cm_all_heading_1L"]],      panel_id_1L_chr = "cm_all",      hidden_1L_lgl = !identical(def_t, "all"))),',
    '  if (!is.null(report_ls[["cm_extra_ls"]])) as.character(make_confusion_heatmap_html(report_ls[["cm_extra_ls"]], report_ls[["cm_extra_heading_1L"]], panel_id_1L_chr = "cm_extra", hidden_1L_lgl = TRUE))',
    ')',
    'knitr::asis_output(paste(cm_panels_chr, collapse = "\\n"))',
    "```",
    "",
    "### 2. Data Input Issues",
    "",
    "```{r issues_callout}",
    'make_callout_html(',
    '  "Unified Data Input & Scope Triage Queue",',
    '  paste0(',
    '    "Combines medication-only intervention scope exclusions (<strong>", report_ls[["n_med_excl"]], " row(s) across ", report_ls[["n_med_studies"]], " study/studies</strong>), ",',
    '    "logged review notes, Summary vs. Extended sheet mismatches (Tab 3A), currency index alerts (Tab 3B), and automated text/extraction checks. ",',
    '    "Scope exclusions and study-level notes stay visible across all Record-set tiers so they are never hidden by default filters."',
    '  ),',
    '  tone_1L_chr = if (report_ls[["n_med_excl"]] > 0L) "warn" else "info"',
    ')',
    "```",
    "",
    "```{r issues_bars}",
    'cnt <- report_ls[["issues_counts_int"]]',
    'knitr::asis_output(paste(',
    '  as.character(make_tier_filter_bar_html("dt_issues", cnt[["interv"]], cnt[["primary"]], cnt[["priority"]], cnt[["all"]], default_tier_1L_chr = report_ls[["default_tier_1L"]])),',
    '  as.character(make_quick_filter_bar_html("dt_issues", "prio-col", "Priority:", list(',
    '    list(label = "All Priorities", pattern = ""),',
    '    list(label = "High - Check Source", pattern = "^High -"),',
    '    list(label = "Medium - Review", pattern = "^Medium -"),',
    '    list(label = "Low - Info / Resolved", pattern = "^Low -")',
    '  ))),',
    '  as.character(make_quick_filter_bar_html("dt_issues", "orig-col", "Flag source:", list(',
    '    list(label = "All Sources", pattern = ""),',
    '    list(label = "Scope Exclusion (Med-Only)", pattern = "^Scope Exclusion"),',
    '    list(label = "Logged Review Note", pattern = "^Logged Review Note"),',
    '    list(label = "Summary vs. Extended", pattern = "^Summary vs"),',
    '    list(label = "Currency Index", pattern = "^Currency Index"),',
    '    list(label = "Auto Check", pattern = "^Auto Check")',
    '  ))),',
    '  sep = "\\n"',
    '))',
    "```",
    "",
    "```{r issues_dt}",
    'make_reviewer_dt(',
    '  report_ls[["issues_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Data_Input_Issues"),',
    '  default_tier_1L_chr = report_ls[["default_tier_1L"]],',
    '  badge_cols_chr      = c("Priority", "Flag Source"),',
    '  wrap_id_1L_chr      = "dt_issues"',
    ')',
    "```",
    "",
    "### 3. Currency & Sheet Checks",
    "",
    "```{r conv_callout}",
    'make_callout_html(',
    '  "Two Separate Audits: Sheet Cross-Checks (3A) vs. Currency Indices (3B)",',
    '  paste0(',
    '    "<strong>3A (Comparison-level)</strong> flags specific rows where the Summary sheet ICER/cost conflicts with the Extended sheet incremental cost and outcome. ",',
    '    "<strong>3B (Study-level)</strong> tracks only the health of the official PPP/CPI conversion index (observed vs. projected, fallback, or missing) — a row mismatch in 3A does not mean the country index in 3B is wrong."',
    '  ),',
    '  tone_1L_chr = "info"',
    ')',
    "```",
    "",
    "#### 3A. Comparison-Level Cross-Checks (Summary vs. Extended Sheets)",
    "",
    "```{r comp_chk_bars}",
    'cnt <- report_ls[["comp_counts_int"]]',
    'if (cnt[["all"]] > 0L) {',
    '  knitr::asis_output(paste(',
    '    as.character(make_tier_filter_bar_html("dt_comp_chk", cnt[["interv"]], cnt[["primary"]], cnt[["priority"]], cnt[["all"]], default_tier_1L_chr = report_ls[["default_tier_1L"]])),',
    '    as.character(make_quick_filter_bar_html("dt_comp_chk", "chk-col", "Check status:", list(',
    '      list(label = "All Flagged / Checked", pattern = ""),',
    '      list(label = "High - Sheet Mismatch", pattern = "^High -"),',
    '      list(label = "Medium - Minor / Check", pattern = "^Medium -"),',
    '      list(label = "Low - Approx Cost Index", pattern = "^Low -"),',
    '      list(label = "OK - Aligned", pattern = "^OK -")',
    '    ))),',
    '    sep = "\\n"',
    '  ))',
    '}',
    "```",
    "",
    "```{r comp_chk_dt}",
    'make_reviewer_dt(',
    '  report_ls[["conv_ls"]][["comp_display_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Summary_vs_Extended_Checks"),',
    '  default_tier_1L_chr = report_ls[["default_tier_1L"]],',
    '  badge_cols_chr      = c("Check Status"),',
    '  wrap_id_1L_chr      = "dt_comp_chk"',
    ')',
    "```",
    "",
    "#### 3B. Study-Level Currency & Price-Year Index Health",
    "",
    "```{r paper_idx_bar}",
    'make_quick_filter_bar_html("dt_paper_idx", "idx-col", "Index status:", list(',
    '  list(label = "All Studies", pattern = ""),',
    '  list(label = "High - Missing Index", pattern = "^High -"),',
    '  list(label = "Medium - Projected / Spread", pattern = "^Medium -"),',
    '  list(label = "Low - Fallback Index", pattern = "^Low -"),',
    '  list(label = "OK - Official Observed", pattern = "^OK -")',
    '), show_reset_lgl = TRUE)',
    "```",
    "",
    "```{r paper_idx_dt}",
    'make_reviewer_dt(',
    '  report_ls[["conv_ls"]][["papers_display_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Currency_Index_Audit"),',
    '  badge_cols_chr      = c("Index Status"),',
    '  wrap_id_1L_chr      = "dt_paper_idx"',
    ')',
    "```",
    "",
    "```{r harm_hdr, results='asis'}",
    'if (nrow(report_ls[["conv_ls"]][["harm_summary_tb"]]) > 0L) cat("\\n#### 3C. Cost Conversion Tag Summary\\n\\n")',
    "```",
    "",
    "```{r harm_dt}",
    'if (nrow(report_ls[["conv_ls"]][["harm_summary_tb"]]) > 0L) {',
    '  make_reviewer_dt(report_ls[["conv_ls"]][["harm_summary_tb"]], export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Conversion_Tags"), compact_lgl = TRUE)',
    '}',
    "```",
    "",
    "### 4. CE Assessment",
    "",
    "```{r ce_callout}",
    'make_callout_html(',
    '  "How Automated CE Scoring (Tables A-D) Works",',
    '  paste0(',
    '    "Automated verdicts apply the review WTP thresholds (<strong>AUD 64,000</strong> and <strong>AUD 96,000</strong> per QALY/DALY; <strong>60%</strong> probability cut-off). ",',
    '    "<strong>Action: Check disagreement</strong> rows are true conflicts between the human Reviewer Verdict and the automated rules. ",',
    '    "<strong>Verify in paper (no CI extracted)</strong> rows occur when no 95% CI or probability was extracted (so rules default to Uncertain), while the human verdict matches the point estimate. ",',
    '    "Agreed rows are omitted from the queue below and can be viewed on <strong>Tab 8 (Full Dataset)</strong>."',
    '  ),',
    '  tone_1L_chr = "info"',
    ')',
    "```",
    "",
    "#### Review Status Breakdown (1 per Interv vs. 1 per Comp vs. All Records)",
    "",
    "```{r ce_tier_sum}",
    'make_reviewer_dt(report_ls[["tier_summary_tb"]], export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_CE_Status_Summary"), badge_cols_chr = c("Review Status"), compact_lgl = TRUE)',
    "```",
    "",
    "```{r disag_hdr, results='asis'}",
    'if (nrow(report_ls[["disag_summary_tb"]]) > 0L) cat("\\n#### True Disagreement Patterns\\n\\n")',
    "```",
    "",
    "```{r disag_sum}",
    'if (nrow(report_ls[["disag_summary_tb"]]) > 0L) {',
    '  make_reviewer_dt(report_ls[["disag_summary_tb"]], export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_CE_Disagreement_Patterns"), compact_lgl = TRUE)',
    '}',
    "```",
    "",
    "#### Comparison-Level CE Review Queue (Non-Agreed Rows)",
    "",
    "```{r ce_bars}",
    'cnt <- report_ls[["ce_counts_int"]]',
    'knitr::asis_output(paste(',
    '  as.character(make_tier_filter_bar_html("dt_ce", cnt[["interv"]], cnt[["primary"]], cnt[["priority"]], cnt[["all"]], default_tier_1L_chr = report_ls[["default_tier_1L"]])),',
    '  as.character(make_quick_filter_bar_html("dt_ce", "status-col", "Review status:", list(',
    '    list(label = "All Non-Agreed", pattern = ""),',
    '    list(label = "Disagreements Only", pattern = "^Action: Check disagreement"),',
    '    list(label = "Negative ICER / Unit", pattern = "^Action: (Check negative|Confirm outcome)"),',
    '    list(label = "Verify (No CI)", pattern = "^Verify in paper"),',
    '    list(label = "Natural / ROI Judgement", pattern = "^(Natural-unit|ROI > 1)"),',
    '    list(label = "Not Scored", pattern = "^Not scored")',
    '  ))),',
    '  sep = "\\n"',
    '))',
    "```",
    "",
    "```{r ce_dt}",
    'make_reviewer_dt(',
    '  report_ls[["ce_check_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_CE_Assessment_Queue"),',
    '  default_tier_1L_chr = report_ls[["default_tier_1L"]],',
    '  badge_cols_chr      = c("Review Status", "Summary vs. Ext."),',
    '  wrap_id_1L_chr      = "dt_ce"',
    ')',
    "```",
    "",
    "### 5. Overlapping & Dropped Comparisons",
    "",
    "#### 5A. Overlapping Metrics (QALY Kept vs. INMB / CBA / ROI Omitted)",
    "",
    "```{r ov_bar}",
    'if (nrow(report_ls[["overlap_tb"]]) > 0L) {',
    '  make_quick_filter_bar_html("dt_overlap", "dup-col", "Duplicate action:", list(',
    '    list(label = "All", pattern = ""),',
    '    list(label = "Omitted (QALY kept)", pattern = "^Omitted"),',
    '    list(label = "Kept — confirm if QALY/DALY", pattern = "^Kept")',
    '  ), show_reset_lgl = TRUE)',
    '}',
    "```",
    "",
    "```{r ov_dt}",
    'make_reviewer_dt(',
    '  report_ls[["overlap_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Overlapping_Metrics"),',
    '  badge_cols_chr      = c("Duplicate Action"),',
    '  wrap_id_1L_chr      = "dt_overlap"',
    ')',
    "```",
    "",
    "#### 5B. Comparisons Dropped by '1 per Intervention' & Medication-Only Scope Rules",
    "",
    "```{r drop5b_callout}",
    'make_callout_html(',
    '  "Audit Trail for 1-per-Intervention Selection & Medication-Only Exclusions",',
    '  paste0(',
    '    "Lists every comparison excluded as a standalone pharmacotherapy/medication intervention, dropped because a higher-priority comparator was retained for the same Study &times; Intervention ",',
    '    "(<em>TAU/Standard care &gt; Waitlist/No treatment &gt; Single-component pharmacotherapy &gt; Other monotherapy &gt; Combination comparator &gt; Active head-to-head</em>), ",',
    '    "or retained as a <em>head-to-head comparator only</em> when no standard/usual-care arm existed in that study."',
    '  ),',
    '  tone_1L_chr = "info"',
    ')',
    "```",
    "",
    "```{r drop5b_bar}",
    'if (nrow(report_ls[["interv_dropped_tb"]]) > 0L) {',
    '  make_quick_filter_bar_html("dt_drop5b", "selact-col", "Selection action:", list(',
    '    list(label = "All Audited Rows", pattern = ""),',
    '    list(label = "Excluded: Med-Only Intervention", pattern = "^Excluded: medication-only"),',
    '    list(label = "Dropped: Head-to-Head", pattern = "^Dropped: active head-to-head"),',
    '    list(label = "Dropped: Secondary to TAU", pattern = "^Dropped: secondary to TAU"),',
    '    list(label = "Dropped: Waitlist / Combo / Psych / Other", pattern = "^Dropped: (secondary to Waitlist|more complex|psychotherapy|secondary comparator)"),',
    '    list(label = "Kept (Head-to-Head Only)", pattern = "^Kept \\\\(head-to-head")',
    '  ), show_reset_lgl = TRUE)',
    '}',
    "```",
    "",
    "```{r drop5b_dt}",
    'make_reviewer_dt(',
    '  report_ls[["interv_dropped_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_1perInterv_Dropped_Audit"),',
    '  badge_cols_chr      = c("Selection Action"),',
    '  wrap_id_1L_chr      = "dt_drop5b"',
    ')',
    "```",
    "",
    "### 6. Fixes Already Made",
    "",
    "```{r chg_callout}",
    'make_callout_html(',
    '  "Changes Already Applied to the Locked Dataset",',
    '  "Logged for full auditability so reviewers do not re-check alignment or recovery fixes already completed.",',
    '  tone_1L_chr = "ok"',
    ')',
    "```",
    "",
    "```{r chg_dt}",
    'make_reviewer_dt(',
    '  report_ls[["changes_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Fixes_Already_Made"),',
    '  badge_cols_chr      = c("Change Type", "Review Status"),',
    '  wrap_id_1L_chr      = "dt_changes"',
    ')',
    "```",
    "",
    "### 7. Study Index",
    "",
    "```{r idx_callout}",
    'make_callout_html(',
    '  "One Row per Study — Click Any Study to Inspect All Rows",',
    '  "Sorted with medication-only exclusions, manual review notes, sheet mismatches, and disagreements at the top. Click any <strong>Author / Year</strong> link to jump straight to Tab 8 (Full Dataset) filtered to all records for that study.",',
    '  tone_1L_chr = "info"',
    ')',
    "```",
    "",
    "```{r study_idx_dt}",
    'make_reviewer_dt(',
    '  report_ls[["study_index_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Study_Index"),',
    '  badge_cols_chr      = c("Index Status"),',
    '  wrap_id_1L_chr      = "dt_study_idx",',
    '  study_drill_lgl     = TRUE',
    ')',
    "```",
    "",
    "### 8. Full Dataset",
    "",
    "```{r full_bars}",
    'cnt <- report_ls[["full_counts_int"]]',
    'knitr::asis_output(paste(',
    '  as.character(make_tier_filter_bar_html("dt_full", cnt[["interv"]], cnt[["primary"]], cnt[["priority"]], cnt[["all"]], default_tier_1L_chr = report_ls[["default_tier_1L"]])),',
    '  as.character(make_quick_filter_bar_html("dt_full", "status-col", "Review status:", list(',
    '    list(label = "All Statuses", pattern = ""),',
    '    list(label = "Disagreements Only", pattern = "^Action: Check disagreement"),',
    '    list(label = "Verify (No CI)", pattern = "^Verify in paper"),',
    '    list(label = "Agreed", pattern = "^Agreed"),',
    '    list(label = "Unit / Natural / ROI", pattern = "^(Action: Confirm|Natural-unit|ROI > 1)"),',
    '    list(label = "Not Scored", pattern = "^Not scored")',
    '  ))),',
    '  sep = "\\n"',
    '))',
    "```",
    "",
    "```{r full_dt}",
    'make_reviewer_dt(',
    '  report_ls[["full_tb"]],',
    '  export_title_1L_chr = paste0(report_ls[["cohort_tag_1L"]], "_Full_Dataset"),',
    '  default_tier_1L_chr = report_ls[["default_tier_1L"]],',
    '  badge_cols_chr      = c("Review Status", "Summary vs. Ext.", "Index Status", "Interv. Rule Status"),',
    '  wrap_id_1L_chr      = "dt_full"',
    ')',
    "```"
  )
}

# ---- Knit, Write & Print ----

#' Knit a standalone self-contained HTML validation report into `out_html_1L_chr`
#' @param report_ls Output list from `make_cohort_report_ls()`.
#' @param out_html_1L_chr Full destination `.html` file path outside local repo.
#' @return Invisibly returns normalised output path.
knit_cohort_review_html <- function(report_ls, out_html_1L_chr) {
  assert_html_review_deps()
  assert_external_output_dir(dirname(out_html_1L_chr))

  tmp_dir  <- tempfile(pattern = "val_html_")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  rmd_path <- file.path(tmp_dir, paste0(report_ls[["cohort_tag_1L"]], "_Review.Rmd"))
  title_1L <- sprintf("%s Cohort — Input Validation & CE Review", report_ls[["cohort_1L"]])
  sub_1L <- sprintf(
    "%d studies | %d (1 per Intervention) | %d (1 per Comparison) | %d total records | Perspective priority: %s",
    report_ls[["n_studies"]], report_ls[["n_interv"]], report_ls[["n_primary"]],
    report_ls[["n_all"]], report_ls[["persp_order_lbl_1L"]]
  )
  gen_1L   <- format(Sys.time(), "%d %b %Y, %H:%M %Z")

  writeLines(enc2utf8(make_reviewer_rmd_chr(title_1L, sub_1L, gen_1L)), rmd_path, useBytes = TRUE)

  env_render <- new.env(parent = globalenv())
  env_render[["report_ls"]] <- report_ls

  rmarkdown::render(
    input             = rmd_path,
    output_file       = basename(out_html_1L_chr),
    output_dir        = dirname(out_html_1L_chr),
    intermediates_dir = tmp_dir,
    knit_root_dir     = tmp_dir,
    envir             = env_render,
    quiet             = TRUE
  )
  invisible(normalizePath(out_html_1L_chr, winslash = "/", mustWork = TRUE))
}

#' Build and export both International and Australia standalone HTML review reports
#' @param out_dir_1L_chr External output directory (strictly outside local repo).
#' @param lock_dir_1L_chr Optional directory with locked `.rds` cohort files if not already in `.GlobalEnv`.
#' @param default_tier_1L_chr Initial default Record-set tier (`"primary"` or `"interv"`).
#' @param intl_gt_high_not_ce_1L_lgl Logical; Table D Note 1 toggle for International studies.
#' @param persp_priority_chr Character permutation of `c("Societal", "Healthcare", "Payer")`.
#' @param file_suffix_1L_chr Optional filename suffix (e.g., `"_societal"` or `""`).
#' @return Named list of generated paths and report bundles.
write_validation_reports_html <- function(out_dir_1L_chr,
                                          lock_dir_1L_chr            = NULL,
                                          default_tier_1L_chr        = "primary",
                                          intl_gt_high_not_ce_1L_lgl = TRUE,
                                          persp_priority_chr         = c("Societal", "Healthcare", "Payer"),
                                          file_suffix_1L_chr         = "") {
  assert_html_review_deps()
  out_abs_1L <- assert_external_output_dir(out_dir_1L_chr)

  intl_ls     <- get_cached_ls("intl_fix3",      "intl_fix3.rds",      lock_dir_1L_chr)
  intl_prev   <- get_cached_ls("intl_all_persp", "intl_all_persp.rds", lock_dir_1L_chr)
  if (is.null(intl_prev)) intl_prev <- get_cached_ls("intl_tb", "intl_tb.rds", lock_dir_1L_chr)

  aus_all_ls  <- get_cached_ls("aus_rev_allp",   "aus_rev_allp.rds",   lock_dir_1L_chr)
  aus_prio_ls <- get_cached_ls("aus_rev_prio",   "aus_rev_prio.rds",   lock_dir_1L_chr)
  aus_def_obj <- get_cached_ls("aus_def",        "aus_def.rds",        lock_dir_1L_chr)

  sfx_1L <- if (!is.null(file_suffix_1L_chr) && nzchar(trimws(file_suffix_1L_chr))) trimws(file_suffix_1L_chr) else ""
  res_ls <- list()

  if (!is.null(intl_ls)) {
    intl_rep <- make_cohort_report_ls(
      cohort_1L_chr              = "International",
      cohort_ls                  = intl_ls,
      prio_ls                    = NULL,
      prev_obj                   = intl_prev,
      intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl,
      default_tier_1L_chr        = default_tier_1L_chr,
      persp_priority_chr         = persp_priority_chr
    )
    intl_html <- file.path(out_abs_1L, paste0("INTL_Input_Validation_Review", sfx_1L, ".html"))
    knit_cohort_review_html(intl_rep, intl_html)
    res_ls[["intl"]] <- list(path = intl_html, report_ls = intl_rep)
  } else {
    warning("Skipped International report: `intl_fix3` not found in global environment or lock_dir_1L_chr.", call. = FALSE)
  }

  if (!is.null(aus_all_ls)) {
    aus_rep <- make_cohort_report_ls(
      cohort_1L_chr              = "Australia",
      cohort_ls                  = aus_all_ls,
      prio_ls                    = aus_prio_ls,
      prev_obj                   = aus_def_obj,
      intl_gt_high_not_ce_1L_lgl = FALSE,
      default_tier_1L_chr        = default_tier_1L_chr,
      persp_priority_chr         = persp_priority_chr
    )
    aus_html <- file.path(out_abs_1L, paste0("AUS_Input_Validation_Review", sfx_1L, ".html"))
    knit_cohort_review_html(aus_rep, aus_html)
    res_ls[["aus"]] <- list(path = aus_html, report_ls = aus_rep)
  } else {
    warning("Skipped Australia report: `aus_rev_allp` not found in global environment or lock_dir_1L_chr.", call. = FALSE)
  }

  res_ls
}

#' Print concise console summary (filename only; full paths redacted for public-repo safety)
#' @param res_ls Output list returned by `write_validation_reports_html()`.
#' @return Invisibly returns `res_ls`.
print_validation_summary <- function(res_ls) {
  for (nm in names(res_ls)) {
    item <- res_ls[[nm]]
    rep  <- item[["report_ls"]]
    f_mb <- round(file.info(item[["path"]])[["size"]] / (1024 * 1024), 2L)
    cat(sprintf("\n================ %s (%s MB) ================\n", rep[["cohort_1L"]], f_mb))
    cat(sprintf("File: %s\n", basename(item[["path"]])))
    cat(sprintf("Perspective priority: %s\n", rep[["persp_order_lbl_1L"]]))
    cat(sprintf(
      "Records: %d (1/Interv) | %d (1/Comp) | %d (Priority) | %d (All) | %d Studies\n",
      rep[["n_interv"]], rep[["n_primary"]], rep[["n_priority"]], rep[["n_all"]], rep[["n_studies"]]
    ))
    cat(sprintf(
      "Tab 2 Data Input Issues: %d High / %d Total (incl. %d med-only rows in %d studies)\n",
      sum(rep[["issues_tb"]][["Priority"]] == "High - Check Source"),
      nrow(rep[["issues_tb"]]), rep[["n_med_excl"]], rep[["n_med_studies"]]
    ))
    cat(sprintf(
      "Tab 3 Sheet Mismatches: %d High / %d Med | Index Flags: %d High / %d Med\n",
      rep[["conv_ls"]][["n_row_high"]], rep[["conv_ls"]][["n_row_med"]],
      rep[["conv_ls"]][["n_idx_high"]], rep[["conv_ls"]][["n_idx_med"]]
    ))
    cat(sprintf(
      "Tab 5B Audited Drops/Exclusions: %d rows | Tab 5A Overlapping Metrics: %d rows\n",
      nrow(rep[["interv_dropped_tb"]]), nrow(rep[["overlap_tb"]])
    ))
  }
  invisible(res_ls)
}


# Toggle `persp_priority_chr` here as needed (e.g., c("Healthcare", "Payer", "Societal"))
val_html_res_ls <- write_validation_reports_html(
  out_dir_1L_chr             = html_out_1L,
  lock_dir_1L_chr            = lock_dir_use,
  default_tier_1L_chr        = "interv",
  intl_gt_high_not_ce_1L_lgl = TRUE,
  persp_priority_chr         = c("Societal", "Healthcare", "Payer"),
  file_suffix_1L_chr         = ""
)
print_validation_summary(val_html_res_ls)


