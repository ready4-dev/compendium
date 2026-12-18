#' Flag Rows Where Cost Text Indicates Savings but Numeric Cost Is Positive
#'
#' Identifies potential sign inversions where source text describes cost
#' savings (`"cost saving"`, `"net saving"`, `"savings"`) yet
#' `Incremental_Cost` is strictly greater than zero, or where Stage 2 QA
#' flagged `"COST_MASTER_EXT_DISAGREE"`.
#'
#' @param master_ci_tb Master evaluation tibble with `Incremental_Cost` and QA columns.
#'
#' @return Filtered tibble of candidate sign-discrepancy rows.
#' @export
validate_cost_direction_signs <- function(master_ci_tb) {
  if (!"Incremental_Cost" %in% names(master_ci_tb)) return(tibble::tibble())
  txt_col <- if ("Matched_Cost_Ext_Text" %in% names(master_ci_tb)) {
    dplyr::coalesce(master_ci_tb$Matched_Cost_Ext_Text, master_ci_tb$Final_Result_Text, "")
  } else if ("Final_Result_Text" %in% names(master_ci_tb)) {
    dplyr::coalesce(master_ci_tb$Final_Result_Text, "")
  } else {
    rep("", nrow(master_ci_tb))
  }

  master_ci_tb %>%
    dplyr::mutate(
      .cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      .cost_txt = txt_col,
      .says_saving = stringr::str_detect(stringr::str_to_lower(.data$.cost_txt), "cost saving|net saving|savings"),
      .saving_pos = .data$.says_saving & !is.na(.data$.cost_num) & .data$.cost_num > 0
    ) %>%
    dplyr::filter(.data$.saving_pos | stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "COST_MASTER_EXT_DISAGREE")) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Final_Intervention", "Perspective", "Statistic_Type",
      "Incremental_Cost", "Cost_Point_Source", ".cost_txt", "QA_Flags"
    )))
}

#' Validate Cross-Sheet Row Alignment Between Summary and Extended Workbooks
#'
#' Detects accidental Excel partial-column sorts or row shifts by comparing
#' author surnames, publication years, pricing years, and TF-IDF content
#' similarity across `Paper_id` joins between `summary_tb` and `extended_tb`.
#'
#' @param summary_tb Summary input tibble.
#' @param extended_tb Extended input tibble.
#' @param schema_report_tb Optional schema report tibble from [validate_input_schema()].
#' @param stop_on_severe_shift_lgl Logical scalar; if `TRUE`, halts execution when
#'   severe cross-sheet misalignment is detected.
#' @param min_other_score_dbl Minimum TF-IDF score against another paper to flag misalignment.
#' @param min_score_margin_dbl Minimum score margin over self-match to flag misalignment.
#' @param severe_min_n_int Minimum misaligned paper count for a `"SEVERE_SHIFT"` status.
#' @param severe_min_prop_dbl Minimum misaligned paper proportion for `"SEVERE_SHIFT"`.
#'
#' @return A list with `report_rows_tb` (summary audit rows) and `detail_tb` (per-paper diagnostics).
#' @export
validate_cross_sheet_alignment <- function(
    summary_tb,
    extended_tb,
    schema_report_tb         = NULL,
    stop_on_severe_shift_lgl = TRUE,
    min_other_score_dbl      = 10,
    min_score_margin_dbl     = 6,
    severe_min_n_int         = 4L,
    severe_min_prop_dbl      = 0.25
) {
  resolve_col <- function(df, sheet_nm, canonical_chr, fallback_chr) {
    if (!is.null(schema_report_tb)) {
      hit <- schema_report_tb$Matched_Col[
        schema_report_tb$Sheet == sheet_nm &
          schema_report_tb$Canonical == canonical_chr &
          !is.na(schema_report_tb$Matched_Col)
      ]
      if (length(hit) > 0L && hit[[1L]] %in% names(df)) return(hit[[1L]])
    }
    cand <- intersect(fallback_chr, names(df))
    if (length(cand) > 0L) cand[[1L]] else NA_character_
  }

  s_id   <- resolve_col(summary_tb,  "summary",  "Paper_id",                      c("Paper_id", "paper_id"))
  e_id   <- resolve_col(extended_tb, "extended", "paper_id",                      c("paper_id", "Paper_id"))
  s_auth <- resolve_col(summary_tb,  "summary",  "Lead author (Year)",            c("Lead author (Year)", "Author_Year"))
  e_auth <- resolve_col(extended_tb, "extended", "Author_Year",                   c("Author_Year", "Lead author (Year)"))
  s_yr   <- resolve_col(summary_tb,  "summary",  "Year of pricing & Discounting", c("Year of pricing & Discounting", "Year_of_Pricing"))
  e_yr   <- resolve_col(extended_tb, "extended", "Year_of_Pricing",               c("Year_of_Pricing"))
  e_res  <- resolve_col(extended_tb, "extended", "Results",                       c("Results", "ICER_Text"))
  s_ce   <- get_summary_ce_result_cols(summary_tb)

  if (is.na(s_id) || is.na(e_id)) {
    return(list(report_rows_tb = tibble::tibble(), detail_tb = tibble::tibble()))
  }

  get_col_chr <- function(df, col_nm) {
    if (!is.na(col_nm) && col_nm %in% names(df)) as.character(df[[col_nm]]) else rep(NA_character_, nrow(df))
  }

  sum_text_cols <- unique(c(
    intersect(c("Target population", "Intervention description", "Comparator", "Costs", "Outcomes", "Delivery settings"), names(summary_tb)),
    s_ce
  ))

  sum_agg <- summary_tb %>%
    dplyr::mutate(.pid = as.character(.data[[s_id]])) %>%
    dplyr::group_by(.data$.pid) %>%
    dplyr::summarise(
      Sum_Author  = dplyr::first(stats::na.omit(get_col_chr(dplyr::pick(dplyr::everything()), s_auth))),
      Sum_Surname = stringr::str_to_lower(stringr::str_extract(.data$Sum_Author, "^[A-Za-z'\\-]+")),
      Sum_PubYr   = stringr::str_extract(.data$Sum_Author, "(19|20)\\d{2}"),
      Sum_PriceYr = dplyr::first(stats::na.omit(stringr::str_extract(get_col_chr(dplyr::pick(dplyr::everything()), s_yr), "(19|20)\\d{2}"))),
      Sum_Text    = paste(stats::na.omit(unlist(dplyr::pick(dplyr::all_of(sum_text_cols)), use.names = FALSE)), collapse = " "),
      .groups     = "drop"
    ) %>%
    dplyr::rename(Paper_id = ".pid")

  ext_agg <- tibble::tibble(
    Paper_id    = as.character(extended_tb[[e_id]]),
    Ext_Author  = get_col_chr(extended_tb, e_auth),
    Ext_PriceYr = stringr::str_extract(get_col_chr(extended_tb, e_yr), "(19|20)\\d{2}"),
    Ext_Results = get_col_chr(extended_tb, e_res)
  ) %>%
    dplyr::mutate(
      Ext_Surname = stringr::str_to_lower(stringr::str_extract(.data$Ext_Author, "^[A-Za-z'\\-]+")),
      Ext_PubYr   = stringr::str_extract(.data$Ext_Author, "(19|20)\\d{2}")
    ) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)

  joined <- dplyr::inner_join(sum_agg, ext_agg, by = "Paper_id")
  n_p    <- nrow(joined)

  stop_toks <- c(
    "cost", "costs", "qaly", "qalys", "daly", "dalys", "icer", "dominant", "dominated",
    "incremental", "perspective", "health", "healthcare", "sector", "societal", "total",
    "intervention", "control", "usual", "care", "year", "years", "month", "months",
    "point", "points", "gained", "averted", "lower", "higher", "from", "with", "that",
    "this", "were", "mean", "difference", "differences", "statistically", "significant",
    "probability", "effective", "effectiveness", "bias", "corrected", "bootstrap", "group",
    "groups", "study", "model", "based", "analysis", "adults", "people", "patients",
    "reported", "both", "across", "between", "compared", "comparator", "table", "results",
    "abstract", "section", "follow", "base", "case", "provider", "system", "service", "services"
  )
  tok_fn <- function(x) {
    validate_tokenize_comparison_text(
      text_1L             = x,
      include_numbers_lgl = TRUE,
      stop_words_chr      = stop_toks
    )
  }

  sum_toks_ls <- stats::setNames(lapply(joined$Sum_Text, tok_fn), joined$Paper_id)
  doc_freq    <- table(unlist(sum_toks_ls, use.names = FALSE))
  idf_score   <- function(a, b) {
    ov <- intersect(a, b)
    if (length(ov) == 0L) return(0)
    dfv <- as.numeric(doc_freq[ov]); dfv[is.na(dfv)] <- 1
    sum(log((n_p + 1) / dfv))
  }

  self_sc <- best_other_sc <- rep(NA_real_, n_p)
  best_other_pid <- rep(NA_character_, n_p)

  for (i in seq_len(n_p)) {
    rt <- tok_fn(joined$Ext_Results[[i]])
    if (length(rt) == 0L) next
    sc_vec <- vapply(sum_toks_ls, function(st) idf_score(rt, st), numeric(1L))
    pid    <- joined$Paper_id[[i]]
    self_sc[[i]] <- sc_vec[[pid]]
    other_vec    <- sc_vec[names(sc_vec) != pid]
    if (length(other_vec) > 0L) {
      best_other_pid[[i]] <- names(other_vec)[which.max(other_vec)]
      best_other_sc[[i]]  <- max(other_vec)
    }
  }

  res_norm <- stringr::str_squish(dplyr::coalesce(joined$Ext_Results, ""))
  dup_res  <- nzchar(res_norm) & (duplicated(res_norm) | duplicated(res_norm, fromLast = TRUE))

  detail_tb <- joined %>%
    dplyr::mutate(
      Author_Mismatch    = !is.na(.data$Sum_Surname) & !is.na(.data$Ext_Surname) &
        (.data$Sum_Surname != .data$Ext_Surname | .data$Sum_PubYr != .data$Ext_PubYr),
      PriceYr_Mismatch   = !is.na(.data$Sum_PriceYr) & !is.na(.data$Ext_PriceYr) &
        .data$Sum_PriceYr != .data$Ext_PriceYr,
      Duplicate_Results  = dup_res,
      Self_Token_Score   = round(self_sc, 1),
      Best_Other_Paper   = best_other_pid,
      Best_Other_Score   = round(best_other_sc, 1),
      Results_Misaligned = !is.na(self_sc) & !is.na(best_other_sc) &
        (best_other_sc >= min_other_score_dbl) &
        (best_other_sc >= self_sc + min_score_margin_dbl)
    ) %>%
    dplyr::select(
      "Paper_id", "Sum_Author", "Ext_Author", "Author_Mismatch",
      "Sum_PriceYr", "Ext_PriceYr", "PriceYr_Mismatch",
      "Duplicate_Results", "Self_Token_Score", "Best_Other_Paper",
      "Best_Other_Score", "Results_Misaligned"
    )

  n_auth <- sum(detail_tb$Author_Mismatch,    na.rm = TRUE)
  n_yr   <- sum(detail_tb$PriceYr_Mismatch,   na.rm = TRUE)
  n_dup  <- sum(detail_tb$Duplicate_Results,  na.rm = TRUE)
  n_mis  <- sum(detail_tb$Results_Misaligned, na.rm = TRUE)
  severe <- n_mis >= severe_min_n_int && (n_mis / max(1L, n_p)) >= severe_min_prop_dbl

  fmt_ids <- function(flag) {
    ids <- detail_tb$Paper_id[which(flag)]
    if (length(ids) == 0L) "All aligned" else paste(ids, collapse = ", ")
  }

  if (n_auth > 0L) warning("Stage 0 Author_Year mismatch on Paper_id(s): ", fmt_ids(detail_tb$Author_Mismatch), call. = FALSE)
  if (n_yr   > 0L) warning("Stage 0 Year_of_Pricing mismatch on Paper_id(s): ", fmt_ids(detail_tb$PriceYr_Mismatch), call. = FALSE)
  if (n_dup  > 0L) warning("Stage 0 duplicate extended$Results on Paper_id(s): ", fmt_ids(detail_tb$Duplicate_Results), call. = FALSE)

  if (isTRUE(stop_on_severe_shift_lgl) && severe) {
    stop(sprintf(
      "Stage 0 HALT: %d of %d papers (%.0f%%) show misaligned `extended$Results` text (suspected Excel partial-column sort/paste). First affected IDs: %s.",
      n_mis, n_p, 100 * n_mis / n_p,
      paste(utils::head(detail_tb$Paper_id[which(detail_tb$Results_Misaligned)], 10L), collapse = ", ")
    ), call. = FALSE)
  }

  report_rows_tb <- tibble::tribble(
    ~Sheet,        ~Canonical,                   ~Required, ~Matched_Col,                            ~Status,
    "cross_sheet", "Author_Year_Parity",         FALSE,     fmt_ids(detail_tb$Author_Mismatch),      if (n_auth == 0L) "PASS" else "WARNING",
    "cross_sheet", "Year_of_Pricing_Parity",     FALSE,     fmt_ids(detail_tb$PriceYr_Mismatch),     if (n_yr   == 0L) "PASS" else "WARNING",
    "cross_sheet", "Duplicate_Extended_Results", FALSE,     fmt_ids(detail_tb$Duplicate_Results),    if (n_dup  == 0L) "PASS" else "WARNING",
    "cross_sheet", "Results_Content_Alignment",  TRUE,      fmt_ids(detail_tb$Results_Misaligned),   if (severe) "SEVERE_SHIFT" else if (n_mis == 0L) "PASS" else "WARNING"
  )

  list(report_rows_tb = report_rows_tb, detail_tb = detail_tb)
}

#' Check Column-Level Token Overlap Across Paired Summary and Extended Fields
#'
#' Diagnoses potential column-header shifts in `extended_tb` by verifying that
#' paired descriptive columns (`Cost_Components` vs `Costs`, etc.) achieve
#' highest lexical overlap on their own `Paper_id`.
#'
#' @param summary_tb Summary input tibble.
#' @param extended_tb Extended input tibble.
#'
#' @return Tibble summarizing column index, paired column names, and self-match rate.
#' @export
validate_extended_column_boundary <- function(summary_tb, extended_tb) {
  pairs_ls <- list(
    list(ext = "Cost_Components",      sum = "Costs"),
    list(ext = "Consequence_Measures", sum = "Outcomes"),
    list(ext = "Intervention_Type",    sum = "Intervention description"),
    list(ext = "Comparator",           sum = "Comparator"),
    list(ext = "Setting",              sum = "Delivery settings")
  )
  stop_toks <- c("with", "from", "that", "this", "care", "cost", "costs", "health", "mental", "setting")
  tok <- function(x) {
    validate_tokenize_comparison_text(
      text_1L             = x,
      include_numbers_lgl = FALSE,
      stop_words_chr      = stop_toks
    )
  }

  sum_agg <- summary_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(dplyr::across(dplyr::everything(), ~ paste(unique(stats::na.omit(as.character(.x))), collapse = " ")), .groups = "drop")

  dplyr::bind_rows(lapply(pairs_ls, function(p) {
    if (!p$ext %in% names(extended_tb) || !p$sum %in% names(sum_agg)) return(NULL)
    joined <- dplyr::inner_join(
      dplyr::transmute(extended_tb, Paper_id = as.character(.data$paper_id), Ext_Val = .data[[p$ext]]),
      dplyr::transmute(sum_agg, Paper_id = .data$Paper_id, Sum_Val = .data[[p$sum]]),
      by = "Paper_id"
    )
    sum_toks <- stats::setNames(lapply(joined$Sum_Val, tok), joined$Paper_id)
    res <- vapply(seq_len(nrow(joined)), function(i) {
      et <- tok(joined$Ext_Val[[i]])
      if (length(et) == 0L) return(NA_real_)
      scores <- vapply(sum_toks, function(st) length(intersect(et, st)), integer(1L))
      self_s <- scores[[joined$Paper_id[[i]]]]
      max_other <- max(scores[names(scores) != joined$Paper_id[[i]]])
      as.numeric(self_s >= max_other && self_s > 0L)
    }, numeric(1L))
    tibble::tibble(
      Col_Idx       = match(p$ext, names(extended_tb)),
      Extended_Col  = p$ext,
      Summary_Col   = p$sum,
      Self_Best_Pct = round(100 * mean(res, na.rm = TRUE), 1)
    )
  }))
}

#' Validate Raw Input Sheets Against the Pipeline Schema Contract
#'
#' Checks required and optional columns across `raw_data_ls`, detects summary
#' cost-effectiveness result columns, and optionally triggers
#' [validate_cross_sheet_alignment()].
#'
#' @param raw_data_ls Named list of raw input data frames (`summary`, `extended`).
#' @param extraction_scope_chr Extraction mode: `"full"` or `"ce_only"`.
#' @param contract_ls Schema specification list from [make_he_input_contract_ls()].
#' @param strict_lgl Logical scalar; if `TRUE`, halts on missing required columns.
#' @param check_cross_sheet_lgl Logical scalar; if `TRUE`, runs cross-sheet alignment checks.
#' @param stop_on_severe_shift_lgl Logical scalar; passed to [validate_cross_sheet_alignment()].
#'
#' @return Schema validation tibble with optional attribute `"cross_sheet_alignment_tb"`.
#' @export
validate_input_schema <- function(
    raw_data_ls,
    extraction_scope_chr = c("full", "ce_only"),
    contract_ls = make_he_input_contract_ls(extraction_scope_chr),
    strict_lgl = TRUE,
    check_cross_sheet_lgl = TRUE,
    stop_on_severe_shift_lgl = TRUE
) {
  extraction_scope_chr <- match.arg(extraction_scope_chr)
  norm_nm <- function(x) stringr::str_squish(stringr::str_to_lower(x))

  report_ls <- purrr::imap(contract_ls, function(spec_tb, sheet_nm) {
    df <- raw_data_ls[[sheet_nm]]
    if (is.null(df)) {
      sheet_status <- if (sheet_nm == "extended" && extraction_scope_chr == "ce_only") {
        "Missing_Optional_Sheet"
      } else {
        "Missing_Sheet"
      }
      return(tibble::tibble(
        Sheet       = sheet_nm,
        Canonical   = spec_tb$canonical,
        Required    = spec_tb$required & (sheet_status == "Missing_Sheet"),
        Matched_Col = NA_character_,
        Status      = sheet_status
      ))
    }

    raw_cols <- names(df)
    raw_norm <- norm_nm(raw_cols)

    purrr::pmap_dfr(spec_tb, function(canonical, required, aliases) {
      hit_idx <- match(norm_nm(aliases), raw_norm)
      hit_idx <- hit_idx[!is.na(hit_idx)]
      matched <- if (length(hit_idx) > 0L) raw_cols[hit_idx[1L]] else NA_character_

      status <- dplyr::case_when(
        !is.na(matched) & matched == canonical ~ "Exact_Match",
        !is.na(matched)                        ~ "Mapped_Alias",
        required                               ~ "MISSING_REQUIRED",
        TRUE                                   ~ "Missing_Optional"
      )
      tibble::tibble(
        Sheet       = sheet_nm,
        Canonical   = canonical,
        Required    = required,
        Matched_Col = matched,
        Status      = status
      )
    })
  })

  report_tb <- dplyr::bind_rows(report_ls)

  sum_ce_cols <- if (!is.null(raw_data_ls$summary)) get_summary_ce_result_cols(raw_data_ls$summary) else character()
  has_ext_ce <- any(
    report_tb$Sheet == "extended" &
      report_tb$Canonical %in% c("ICER_Text", "Results") &
      report_tb$Status %in% c("Exact_Match", "Mapped_Alias")
  )

  report_tb <- dplyr::bind_rows(
    report_tb,
    tibble::tibble(
      Sheet       = "summary",
      Canonical   = "<CE_Result_Cols>",
      Required    = !has_ext_ce,
      Matched_Col = if (length(sum_ce_cols) > 0L) paste(sum_ce_cols, collapse = "; ") else NA_character_,
      Status      = dplyr::case_when(
        length(sum_ce_cols) > 0L ~ "Detected",
        has_ext_ce               ~ "Missing_Optional",
        TRUE                     ~ "MISSING_REQUIRED"
      )
    )
  )

  n_missing_req <- sum(report_tb$Status %in% c("MISSING_REQUIRED", "Missing_Sheet"))
  if (isTRUE(strict_lgl) && n_missing_req > 0L) {
    print(dplyr::filter(report_tb, .data$Status %in% c("MISSING_REQUIRED", "Missing_Sheet")))
    stop(sprintf("Input schema check failed (%s mode): %d required field(s) missing.", extraction_scope_chr, n_missing_req), call. = FALSE)
  }

  if (isTRUE(check_cross_sheet_lgl) && !is.null(raw_data_ls$summary) && !is.null(raw_data_ls$extended)) {
    cs_ls <- validate_cross_sheet_alignment(
      summary_tb               = raw_data_ls$summary,
      extended_tb              = raw_data_ls$extended,
      schema_report_tb         = report_tb,
      stop_on_severe_shift_lgl = isTRUE(strict_lgl) && isTRUE(stop_on_severe_shift_lgl)
    )
    report_tb <- dplyr::bind_rows(report_tb, cs_ls$report_rows_tb)
    attr(report_tb, "cross_sheet_alignment_tb") <- cs_ls$detail_tb
  }

  report_tb
}

#' Detect Cost-Per-Outcome Ratio Phrases in Cost Text
#'
#' @param text_chr Character vector of extracted cost text snippets.
#'
#' @return Logical vector indicating whether each element expresses a ratio
#'   (e.g., `"cost per QALY"`).
#' @export
validate_is_cost_ratio <- function(text_chr) {
  stringr::str_detect(
    stringr::str_to_lower(text_chr),
    "cost\\s+per|per\\s+qaly|per\\s+daly|per\\s+mde|per\\s+relapse|per\\s+point"
  )
}

#' Detect Ratio Phrases in Outcome Text
#'
#' @param text_chr Character vector of extracted outcome text snippets.
#' @param outcome_ratio_patterns_chr Character vector of regex patterns identifying ratios.
#'
#' @return Logical vector indicating whether each element matches an outcome ratio pattern.
#' @export
validate_is_outcome_ratio <- function(text_chr, outcome_ratio_patterns_chr) {
  pattern_chr <- paste(outcome_ratio_patterns_chr, collapse = "|")
  stringr::str_detect(stringr::str_to_lower(text_chr), pattern_chr)
}

#' Assert That a Logical Flag Vector Contains No Missing Values
#'
#' @param x Logical vector to check.
#' @param flag_name_chr Name of the flag included in the error message if `NA` is found.
#'
#' @return Invisibly returns `NULL`; throws an error if `any(is.na(x))`.
#' @export
validate_logical_flags <- function(x, flag_name_chr) {
  if (any(is.na(x))) {
    stop(paste(flag_name_chr, "contains NA values."), call. = FALSE)
  }
  invisible(NULL)
}

#' Run Structural Error and Plausibility Warning Checks on the Master Table
#'
#' Evaluates grain uniqueness, self-loop comparisons, inverted confidence
#' intervals, missing required fields, and cross-slice value cloning.
#'
#' @param master_tb Master evaluation tibble.
#' @param grain_cols_chr Character vector of columns defining the unique grain.
#'
#' @return A 3-column tibble (`Check`, `Severity`, `Count`).
#' @export
validate_master_table <- function(master_tb, grain_cols_chr) {
  n_dups_int <- master_tb %>%
    dplyr::count(dplyr::across(dplyr::all_of(grain_cols_chr))) %>%
    dplyr::filter(.data$n > 1L) %>%
    nrow()

  n_self_loops_int <- master_tb %>%
    dplyr::filter(
      !is.na(.data$Final_Comparator) &
        .data$Final_Intervention == .data$Final_Comparator
    ) %>%
    nrow()

  n_ci_inverted_int <- master_tb %>%
    dplyr::filter(
      !is.na(.data$CE_CI_Lower) &
        !is.na(.data$CE_CI_Upper) &
        .data$CE_CI_Lower > .data$CE_CI_Upper
    ) %>%
    nrow()

  n_cost_shared_int <- master_tb %>%
    dplyr::filter(!is.na(.data$Incremental_Cost)) %>%
    dplyr::group_by(.data$Paper_id, .data$Incremental_Cost) %>%
    dplyr::filter(
      dplyr::n_distinct(.data$Perspective) > 1L |
        dplyr::n_distinct(.data$Time_Horizon) > 1L
    ) %>%
    nrow()

  n_outcome_shared_int <- master_tb %>%
    dplyr::filter(!is.na(.data$Incremental_Outcome)) %>%
    dplyr::group_by(.data$Paper_id, .data$Outcome_Measure, .data$Incremental_Outcome) %>%
    dplyr::filter(
      dplyr::n_distinct(paste(.data$Final_Intervention, .data$Final_Comparator)) > 1L |
        dplyr::n_distinct(.data$Time_Horizon) > 1L
    ) %>%
    nrow()

  n_icer_persp_clone_int <- master_tb %>%
    dplyr::filter(!is.na(.data$Cost_Effectiveness_Value)) %>%
    dplyr::group_by(.data$Paper_id, .data$Statistic_Type, .data$Cost_Effectiveness_Value) %>%
    dplyr::filter(dplyr::n_distinct(.data$Perspective) > 1L) %>%
    nrow()

  tibble::tribble(
    ~Check,                                     ~Severity, ~Count,
    "Duplicate Grain Keys",                     "Error",   n_dups_int,
    "Self-Loop Comparisons",                    "Error",   n_self_loops_int,
    "Inverted CIs (Low > High)",                "Error",   n_ci_inverted_int,
    "Missing Quality",                          "Error",   sum(is.na(master_tb$Quality)),
    "Missing Perspective",                      "Error",   sum(is.na(master_tb$Perspective) | master_tb$Perspective == ""),
    "Shared Cost Across Perspective/Horizon",   "Warning", n_cost_shared_int,
    "Shared Outcome Across Comparison/Horizon", "Warning", n_outcome_shared_int,
    "Identical CE Value Across Perspectives",   "Warning", n_icer_persp_clone_int
  )
}

#' Summarize Missingness Counts and Percentages Across Core Master Fields
#'
#' @param master_ci_tb Master evaluation tibble.
#'
#' @return Tibble with columns `Column`, `NA_Rows`, and `Pct_NA`.
#' @export
validate_missing_core_fields <- function(master_ci_tb) {
  core_cols <- intersect(
    c(
      "Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon",
      "Outcome_Measure", "Statistic_Type", "Incremental_Cost", "Incremental_Outcome",
      "Cost_Effectiveness_Value", "Cost_Effectiveness_Status"
    ),
    names(master_ci_tb)
  )
  tibble::tibble(
    Column  = core_cols,
    NA_Rows = purrr::map_int(core_cols, ~ sum(is.na(master_ci_tb[[.x]]))),
    Pct_NA  = round(100 * .data$NA_Rows / nrow(master_ci_tb), 1)
  )
}

#' Extract Multi-Arm, Pipe-Delimited, or Ambiguous-Tie Rows for Manual Review
#'
#' @param master_ci_tb Master evaluation tibble.
#'
#' @return Filtered tibble of rows containing `"|"`, `";"`, or `"AMBIGUOUS_TIE"`.
#' @export
validate_multi_arm_and_pipe_rows <- function(master_ci_tb) {
  master_ci_tb %>%
    dplyr::filter(
      stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\||;") |
        stringr::str_detect(dplyr::coalesce(.data$Final_Comparator, ""), "\\||;") |
        stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "AMBIGUOUS_TIE")
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Final_Intervention", "Final_Comparator",
      "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type",
      "Final_Result_Text", "QA_Flags"
    )))
}

#' Check Whether Currency Codes Differ From the Target Currency
#'
#' @param curr_code_chr Character vector of currency codes or symbols.
#' @param target_currency_chr Canonical target currency code (default `"AUD"`).
#'
#' @return Logical vector (`TRUE` where canonical currency is known and not `target_currency_chr`).
#' @export
validate_non_target_currency <- function(curr_code_chr, target_currency_chr = "AUD") {
  canon <- get_canonical_currency_chr(curr_code_chr)
  !is.na(canon) & canon != target_currency_chr
}

#' Run Regression Assertions on Normalized Pipeline Output
#'
#' @param final_normalized_tb Normalized evaluation tibble.
#' @param target_counts_int Length-2 integer vector: expected row count and expected
#'   `NA` count in `Statistic_Type`.
#' @param target_papers_chr Character vector of `Paper_id` values expected to have
#'   `Final_Result_Status == "Dominant"`.
#'
#' @return Invisibly returns `TRUE` when all assertions pass.
#' @export
validate_pipeline_regression <- function(
    final_normalized_tb,
    target_counts_int = c(132L, 2L),
    target_papers_chr = c("511")
) {
  stopifnot(nrow(final_normalized_tb) == target_counts_int[1L])
  stopifnot(sum(is.na(final_normalized_tb$Statistic_Type)) == target_counts_int[2L])
  stopifnot(
    all(
      final_normalized_tb %>%
        dplyr::filter(.data$Paper_id %in% target_papers_chr) %>%
        dplyr::pull(.data$Final_Result_Status) == "Dominant"
    )
  )
  invisible(TRUE)
}

#' Check Whether a Point Estimate Lies Within Its Confidence Interval Bounds
#'
#' Evaluates `lo <= pt <= hi` for numeric confidence interval bounds using a
#' relative rounding tolerance (`max(tol_abs_dbl, tol_rel_dbl * abs(pt))`).
#'
#' @param pt_num Numeric vector of point estimates.
#' @param lo_num Numeric vector of lower confidence bounds.
#' @param hi_num Numeric vector of upper confidence bounds.
#' @param lo_st Character vector of lower bound statuses (`"Numeric"` when bounded).
#' @param hi_st Character vector of upper bound statuses (`"Numeric"` when bounded).
#' @param tol_abs_dbl Absolute rounding tolerance.
#' @param tol_rel_dbl Relative rounding tolerance.
#'
#' @return Logical vector indicating whether each point estimate is bracketed.
#' @keywords internal
validate_point_in_ci_lgl <- function(
    pt_num,
    lo_num,
    hi_num,
    lo_st,
    hi_st,
    tol_abs_dbl = 1e-4,
    tol_rel_dbl = 0.01
) {
  tol <- pmax(tol_abs_dbl, tol_rel_dbl * abs(pt_num))
  ok_lo <- is.na(pt_num) | dplyr::coalesce(lo_st, "") != "Numeric" | is.na(lo_num) |
    (pt_num >= lo_num - tol)
  ok_hi <- is.na(pt_num) | dplyr::coalesce(hi_st, "") != "Numeric" | is.na(hi_num) |
    (pt_num <= hi_num + tol)
  ok_lo & ok_hi
}

#' Validate Scaled Confidence Interval Bounds
#'
#' Checks cost-effectiveness, incremental cost, and incremental outcome
#' confidence intervals for inverted bounds or point estimates falling outside
#' numeric bounds (reusing `validate_point_in_ci_lgl()`).
#'
#' @param master_ci_tb Tibble of Stage 4 harmonised records
#'   (`pipe_res$stage4_ls$master_ci_tb`).
#' @param tol_abs_dbl Numeric scalar; absolute tolerance passed to
#'   `validate_point_in_ci_lgl()` and inverted-bound checks. Default `1e-4`.
#' @param tol_rel_dbl Numeric scalar; relative tolerance passed to
#'   `validate_point_in_ci_lgl()` and inverted-bound checks. Default `0.01`.
#'
#' @return A tibble of flagged rows across available domains (`"CE"`, `"Cost"`,
#'   `"Outcome"`), with `Issue` indicating `"Point_Outside_CI"` and/or
#'   `"Inverted_CI"`. Returns an empty tibble if no issues are found or required
#'   columns are absent.
#' @export
validate_scaled_ci_bounds <- function(
    master_ci_tb,
    tol_abs_dbl = 1e-4,
    tol_rel_dbl = 0.01
) {
  if (is.null(master_ci_tb) || !is.data.frame(master_ci_tb) || nrow(master_ci_tb) == 0L) {
    return(tibble::tibble())
  }

  specs_ls <- list(
    CE = list(
      pt     = "Cost_Effectiveness_Value",
      lo     = "CE_CI_Lower",
      hi     = "CE_CI_Upper",
      lo_st  = "CE_CI_Lower_Status",
      hi_st  = "CE_CI_Upper_Status",
      pt_src = "CE_Point_Source",
      ci_src = "CE_CI_Source",
      lo_pre = "CE_CI_Lower_Pre_Conversion",
      hi_pre = "CE_CI_Upper_Pre_Conversion"
    ),
    Cost = list(
      pt     = "Incremental_Cost",
      lo     = "Cost_CI_Lower",
      hi     = "Cost_CI_Upper",
      lo_st  = "Cost_CI_Lower_Status",
      hi_st  = "Cost_CI_Upper_Status",
      pt_src = "Cost_Point_Source",
      ci_src = "Cost_CI_Source",
      lo_pre = "Cost_CI_Lower_Pre_Conversion",
      hi_pre = "Cost_CI_Upper_Pre_Conversion"
    ),
    Outcome = list(
      pt     = "Incremental_Outcome",
      lo     = "Outcome_CI_Lower",
      hi     = "Outcome_CI_Upper",
      lo_st  = "Outcome_CI_Lower_Status",
      hi_st  = "Outcome_CI_Upper_Status",
      pt_src = "Outcome_Point_Source",
      ci_src = "Outcome_CI_Source",
      lo_pre = NA_character_,
      hi_pre = NA_character_
    )
  )

  get_num_fn <- function(df, col_nm) {
    if (!is.na(col_nm) && col_nm %in% names(df)) {
      suppressWarnings(as.numeric(df[[col_nm]]))
    } else {
      rep(NA_real_, nrow(df))
    }
  }
  get_chr_fn <- function(df, col_nm) {
    if (!is.na(col_nm) && col_nm %in% names(df)) {
      as.character(df[[col_nm]])
    } else {
      rep(NA_character_, nrow(df))
    }
  }

  out_ls <- lapply(names(specs_ls), function(dom_nm) {
    sp <- specs_ls[[dom_nm]]
    req_chr <- c(sp[["pt"]], sp[["lo"]], sp[["hi"]], sp[["lo_st"]], sp[["hi_st"]])
    if (!all(req_chr %in% names(master_ci_tb))) {
      return(NULL)
    }

    pt_num <- get_num_fn(master_ci_tb, sp[["pt"]])
    lo_num <- get_num_fn(master_ci_tb, sp[["lo"]])
    hi_num <- get_num_fn(master_ci_tb, sp[["hi"]])
    lo_st  <- get_chr_fn(master_ci_tb, sp[["lo_st"]])
    hi_st  <- get_chr_fn(master_ci_tb, sp[["hi_st"]])

    in_ci_lgl <- validate_point_in_ci_lgl(
      pt_num      = pt_num,
      lo_num      = lo_num,
      hi_num      = hi_num,
      lo_st       = lo_st,
      hi_st       = hi_st,
      tol_abs_dbl = tol_abs_dbl,
      tol_rel_dbl = tol_rel_dbl
    )
    out_pt_lgl <- !dplyr::coalesce(in_ci_lgl, TRUE)

    bound_tol <- pmax(tol_abs_dbl, tol_rel_dbl * pmax(abs(lo_num), abs(hi_num)))
    inv_lgl <- dplyr::coalesce(lo_st, "") == "Numeric" &
      dplyr::coalesce(hi_st, "") == "Numeric" &
      !is.na(lo_num) & !is.na(hi_num) &
      (lo_num > hi_num + bound_tol)

    flag_idx <- which(out_pt_lgl | inv_lgl)
    if (length(flag_idx) == 0L) {
      return(NULL)
    }

    issue_chr <- ifelse(
      out_pt_lgl[flag_idx] & inv_lgl[flag_idx],
      "Point_Outside_CI; Inverted_CI",
      ifelse(out_pt_lgl[flag_idx], "Point_Outside_CI", "Inverted_CI")
    )

    base_tb <- master_ci_tb[flag_idx, , drop = FALSE] %>%
      dplyr::select(dplyr::any_of(c(
        "Paper_id", "Final_Intervention", "Perspective", "Statistic_Type"
      )))

    detail_tb <- tibble::tibble(
      Domain                  = dom_nm,
      Issue                   = issue_chr,
      Point_Value             = pt_num[flag_idx],
      CI_Lower                = lo_num[flag_idx],
      CI_Upper                = hi_num[flag_idx],
      CI_Lower_Status         = lo_st[flag_idx],
      CI_Upper_Status         = hi_st[flag_idx],
      Point_Source            = get_chr_fn(master_ci_tb, sp[["pt_src"]])[flag_idx],
      CI_Source               = get_chr_fn(master_ci_tb, sp[["ci_src"]])[flag_idx],
      CI_Lower_Pre_Conversion = get_num_fn(master_ci_tb, sp[["lo_pre"]])[flag_idx],
      CI_Upper_Pre_Conversion = get_num_fn(master_ci_tb, sp[["hi_pre"]])[flag_idx]
    )

    qa_tb <- master_ci_tb[flag_idx, , drop = FALSE] %>%
      dplyr::select(dplyr::any_of("QA_Flags"))

    dplyr::bind_cols(base_tb, detail_tb, qa_tb)
  })

  out_ls <- Filter(Negate(is.null), out_ls)
  if (length(out_ls) == 0L) {
    return(tibble::tibble())
  }
  dplyr::bind_rows(out_ls)
}

#' Tokenize Text Into Meaningful Alpha/Numeric Comparison Terms
#'
#' @param text_1L Scalar character string to tokenize.
#' @param include_numbers_lgl Logical scalar; if `TRUE`, extracts multi-digit numbers.
#' @param stop_words_chr Character vector of domain stop-words to exclude.
#'
#' @return Character vector of unique lowercase tokens.
#' @keywords internal
validate_tokenize_comparison_text <- function(
    text_1L,
    include_numbers_lgl = TRUE,
    stop_words_chr      = character()
) {
  x <- stringr::str_to_lower(dplyr::coalesce(as.character(text_1L), ""))
  words <- stringr::str_extract_all(x, "\\b[a-z]{4,}\\b")[[1L]]
  nums <- if (isTRUE(include_numbers_lgl)) {
    stringr::str_extract_all(stringr::str_remove_all(x, ","), "\\b\\d{2,}(?:\\.\\d+)?\\b")[[1L]]
  } else {
    character()
  }
  setdiff(unique(c(words, nums)), stop_words_chr)
}
