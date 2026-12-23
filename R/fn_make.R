

#' Make an active-disagreement summary comparing Review Team vs. Automated Rule verdicts
#' @description Compares review-team verdicts against automated rule verdicts for a
#'   chosen evaluation tier while excluding expected information gaps where the
#'   automated check deferred to `"Uncertain"` (or `"ROI > 1 (judgement call)"`)
#'   because uncertainty figures were absent from the extraction spreadsheet.
#' @param report_ls Output list from [make_cohort_report_ls()] containing `full_tb`
#'   and optionally `manuscript_ls`.
#' @param tier_1L_chr Length-1 character evaluation tier: `"interv"` (default),
#'   `"comp"` / `"primary"`, `"priority"`, or `"all"`.
#' @param rev_col_1L_chr Length-1 character column name for review-team verdicts.
#' @param auto_col_1L_chr Length-1 character column name for automated rule verdicts.
#' @return Named list with `summary_counts_tb`, `verdict_matrix_tb`,
#'   `by_category_tb`, `definite_diff_tb`, `optional_diff_tb`, `active_diff_tb`,
#'   and integer count scalars.
#' @export
make_active_disagreement_ls <- function(
    report_ls,
    tier_1L_chr     = c("interv", "comp", "primary", "priority", "all"),
    rev_col_1L_chr  = "Reviewer Verdict",
    auto_col_1L_chr = "Auto Verdict"
) {
  tier_1L_chr <- match.arg(tier_1L_chr)
  if (identical(tier_1L_chr, "primary")) tier_1L_chr <- "comp"

  ft <- report_ls[["full_tb"]]
  if (!is.data.frame(ft) || nrow(ft) == 0L) {
    stop("report_ls[['full_tb']] is missing or empty.", call. = FALSE)
  }

  wk <- switch(
    tier_1L_chr,
    interv   = dplyr::filter(ft, .data[["Primary (1/Interv)"]] == "Yes"),
    comp     = dplyr::filter(ft, .data[["Primary (1/Comp)"]] == "Yes"),
    priority = dplyr::filter(ft, .data[["In Priority Set"]] == "Yes"),
    all      = ft
  )

  pick_col_chr <- function(df, cands_chr, default_1L_chr = "") {
    hit_1L_chr <- intersect(cands_chr, names(df))[1L]
    if (is.na(hit_1L_chr)) return(rep(default_1L_chr, nrow(df)))
    dplyr::coalesce(as.character(df[[hit_1L_chr]]), default_1L_chr)
  }

  to_bucket_chr <- function(x) {
    low <- tolower(trimws(dplyr::coalesce(as.character(x), "")))
    dplyr::case_when(
      !nzchar(low)                                                  ~ NA_character_,
      grepl("roi\\s*>\\s*1|judgement\\s+call", low)                 ~ "Uncertain",
      grepl("uncertain|inconclusive|unknown|indeterminate", low)    ~ "Uncertain",
      grepl("not\\s+cost[- ]?effective|not\\s+ce|dominated", low)   ~ "Not cost-effective",
      grepl("marginal|borderline", low)                             ~ "Marginal cost-effective",
      grepl("cost[- ]?effective|^ce\\z|dominant", low, perl = TRUE) ~ "Cost-effective",
      TRUE                                                          ~ NA_character_
    )
  }

  study_id_chr  <- pick_col_chr(wk, c("Study ID", "Paper_id"), "")
  sheet_row_chr <- pick_col_chr(wk, c("Sheet Row", "Ref_Code"), "")
  row_idx_int   <- get_summary_row_idx_int(sheet_row_chr)

  raw_interv_chr <- pick_col_chr(wk, c("Intervention", "Intervention_Category"), "Not stated")
  raw_interv_chr[!nzchar(trimws(raw_interv_chr))] <- "Not stated"
  broad_cat_chr <- rep(NA_character_, nrow(wk))

  ms_item_tb <- NULL
  if (is.list(report_ls[["manuscript_ls"]]) && is.list(report_ls[["manuscript_ls"]][["mirror_ls"]])) {
    ms_item_tb <- report_ls[["manuscript_ls"]][["mirror_ls"]][["item_tb"]]
  }
  if (is.data.frame(ms_item_tb) && nrow(ms_item_tb) > 0L &&
      all(c("summary_row_idx", "Study_ID", "Intervention") %in% names(ms_item_tb))) {
    cat_lkp_tb <- ms_item_tb |>
      dplyr::mutate(
        summary_row_idx = as.integer(.data[["summary_row_idx"]]),
        Study_ID        = as.character(.data[["Study_ID"]]),
        Intervention    = trimws(dplyr::coalesce(as.character(.data[["Intervention"]]), ""))
      ) |>
      dplyr::filter(nzchar(.data[["Intervention"]])) |>
      dplyr::group_by(.data[["summary_row_idx"]], .data[["Study_ID"]]) |>
      dplyr::summarise(
        Intervention_Category = paste(unique(.data[["Intervention"]]), collapse = " / "),
        .groups = "drop"
      )
    key_tb <- dplyr::tibble(summary_row_idx = row_idx_int, Study_ID = study_id_chr) |>
      dplyr::left_join(cat_lkp_tb, by = c("summary_row_idx", "Study_ID"))
    broad_cat_chr <- key_tb[["Intervention_Category"]]
  }
  miss_cat_lgl <- is.na(broad_cat_chr) | !nzchar(trimws(broad_cat_chr))
  if (any(miss_cat_lgl)) {
    fallback_chr <- trimws(sub(":.*\\z", "", raw_interv_chr[miss_cat_lgl], perl = TRUE))
    fallback_chr[!nzchar(fallback_chr)] <- raw_interv_chr[miss_cat_lgl][!nzchar(fallback_chr)]
    broad_cat_chr[miss_cat_lgl] <- fallback_chr
  }

  rev_bkt_chr  <- to_bucket_chr(pick_col_chr(wk, rev_col_1L_chr, ""))
  auto_bkt_chr <- to_bucket_chr(pick_col_chr(wk, auto_col_1L_chr, ""))

  is_missing_lgl <- is.na(rev_bkt_chr) | is.na(auto_bkt_chr)
  is_agreed_lgl  <- !is_missing_lgl & (rev_bkt_chr == auto_bkt_chr)
  is_infogap_lgl <- !is_missing_lgl & (auto_bkt_chr == "Uncertain") & (rev_bkt_chr != "Uncertain")
  is_opp_lgl     <- !is_missing_lgl & (
    (rev_bkt_chr == "Cost-effective"     & auto_bkt_chr == "Not cost-effective") |
      (rev_bkt_chr == "Not cost-effective" & auto_bkt_chr == "Cost-effective")
  )
  is_rev_unc_lgl <- !is_missing_lgl & (rev_bkt_chr == "Uncertain") & (auto_bkt_chr != "Uncertain")
  is_bound_lgl   <- !is_missing_lgl & !is_agreed_lgl & !is_infogap_lgl & !is_opp_lgl & !is_rev_unc_lgl

  comp_class_chr <- dplyr::case_when(
    is_missing_lgl ~ "Not scored (missing verdict)",
    is_agreed_lgl  ~ "Agreed",
    is_infogap_lgl ~ "Expected info gap",
    is_opp_lgl     ~ "Opposite verdict",
    is_bound_lgl   ~ "Boundary shift",
    is_rev_unc_lgl ~ "Rules definite, team Uncertain",
    TRUE           ~ "Other"
  )

  prio_chr <- dplyr::case_when(
    is_opp_lgl     ~ "High - Opposite verdict",
    is_bound_lgl   ~ "Medium - Boundary shift",
    is_rev_unc_lgl ~ "Optional check",
    TRUE           ~ "None"
  )

  action_chr <- dplyr::case_when(
    is_opp_lgl ~ paste0(
      "Priority check: extracted spreadsheet numbers point to the opposite conclusion from the review team's verdict. ",
      "Verify the extracted estimate, currency/outcome unit, and comparator against the full paper."
    ),
    is_bound_lgl ~ paste0(
      "Boundary check: extracted figure sits close to the threshold cut-off. ",
      "Confirm whether full-text context supports the review team's category."
    ),
    is_rev_unc_lgl ~ paste0(
      "Optional check: spreadsheet numbers met the rule for a definite verdict while the review team marked Uncertain. ",
      "Keep 'Uncertain' if the full paper reported caveats or uncertainty not captured in the spreadsheet."
    ),
    TRUE ~ "No action needed."
  )

  eval_tb <- dplyr::tibble(
    Priority                = prio_chr,
    `Study ID`              = study_id_chr,
    `Author / Year`         = pick_col_chr(wk, c("Author / Year", "Author_Year"), ""),
    `Sheet Row`             = sheet_row_chr,
    `Intervention Category` = broad_cat_chr,
    `Intervention Detail`   = raw_interv_chr,
    Comparator              = pick_col_chr(wk, "Comparator", ""),
    Perspective             = pick_col_chr(wk, "Perspective", ""),
    `Outcome / Metric`      = pick_col_chr(wk, "Outcome / Metric", ""),
    `Extracted Result`      = pick_col_chr(wk, "Extracted Result", ""),
    `Review Team Verdict`   = rev_bkt_chr,
    `Automated Rule Verdict` = auto_bkt_chr,
    `Suggested Check`       = action_chr,
    .comp_class             = comp_class_chr,
    .is_def_diff            = is_opp_lgl | is_bound_lgl,
    .is_act_diff            = is_opp_lgl | is_bound_lgl | is_rev_unc_lgl
  )

  n_tot_1L  <- nrow(eval_tb)
  n_agr_1L  <- sum(is_agreed_lgl)
  n_gap_1L  <- sum(is_infogap_lgl)
  n_opp_1L  <- sum(is_opp_lgl)
  n_bnd_1L  <- sum(is_bound_lgl)
  n_runc_1L <- sum(is_rev_unc_lgl)
  n_miss_1L <- sum(is_missing_lgl)
  n_def_1L  <- n_opp_1L + n_bnd_1L
  n_act_1L  <- n_def_1L + n_runc_1L

  pct_fn <- function(n_int) {
    if (n_tot_1L == 0L) return(rep("0.0%", length(n_int)))
    sprintf("%.1f%%", 100 * n_int / n_tot_1L)
  }

  summary_counts_tb <- dplyr::tibble(
    `Comparison Group` = c(
      "Agreed (review team and automated rule reached the same verdict)",
      "Expected information gap (automated rule deferred to Uncertain; not flagged)",
      "Active disagreement: Opposite verdict (High priority)",
      "Active disagreement: Threshold boundary shift (Medium priority)",
      "Active disagreement: Automated rule definite, review team Uncertain (Optional)",
      "Not scored (missing verdict)"
    ),
    Evaluations     = c(n_agr_1L, n_gap_1L, n_opp_1L, n_bnd_1L, n_runc_1L, n_miss_1L),
    Share           = pct_fn(c(n_agr_1L, n_gap_1L, n_opp_1L, n_bnd_1L, n_runc_1L, n_miss_1L)),
    `Action Needed` = c("None", "None", "Priority check", "Boundary check", "Optional check", "None")
  )

  bkt_lvls <- c("Cost-effective", "Marginal cost-effective", "Not cost-effective", "Uncertain")
  mat_df <- as.data.frame.matrix(table(
    factor(rev_bkt_chr,  levels = bkt_lvls),
    factor(auto_bkt_chr, levels = bkt_lvls)
  ))
  verdict_matrix_tb <- dplyr::tibble(
    `Review Team Verdict`             = bkt_lvls,
    `Auto: Cost-effective`            = as.integer(mat_df[["Cost-effective"]]),
    `Auto: Marginal cost-effective`   = as.integer(mat_df[["Marginal cost-effective"]]),
    `Auto: Not cost-effective`        = as.integer(mat_df[["Not cost-effective"]]),
    `Auto: Uncertain (Info gap/Same)` = as.integer(mat_df[["Uncertain"]])
  )

  by_category_tb <- eval_tb |>
    dplyr::group_by(.data[["Intervention Category"]]) |>
    dplyr::summarise(
      Evaluations                 = dplyr::n(),
      Agreed                      = sum(.data[[".comp_class"]] == "Agreed"),
      `Expected Info Gaps (Excl.)` = sum(.data[[".comp_class"]] == "Expected info gap"),
      `Opposite Verdicts (High)`  = sum(.data[[".comp_class"]] == "Opposite verdict"),
      `Boundary Shifts (Medium)`  = sum(.data[[".comp_class"]] == "Boundary shift"),
      `Rules Definite, Team Uncert.` = sum(.data[[".comp_class"]] == "Rules definite, team Uncertain"),
      `Total Active Flags`        = sum(.data[[".is_act_diff"]]),
      .groups = "drop"
    ) |>
    dplyr::filter(.data[["Total Active Flags"]] > 0L) |>
    dplyr::arrange(
      dplyr::desc(.data[["Opposite Verdicts (High)"]]),
      dplyr::desc(.data[["Boundary Shifts (Medium)"]]),
      dplyr::desc(.data[["Total Active Flags"]]),
      .data[["Intervention Category"]]
    )

  keep_cols_chr <- c(
    "Priority", "Study ID", "Author / Year", "Sheet Row",
    "Intervention Category", "Intervention Detail", "Comparator",
    "Perspective", "Outcome / Metric", "Extracted Result",
    "Review Team Verdict", "Automated Rule Verdict", "Suggested Check"
  )

  prio_rank_int <- match(
    eval_tb[["Priority"]],
    c("High - Opposite verdict", "Medium - Boundary shift", "Optional check", "None")
  )
  active_diff_tb <- eval_tb |>
    dplyr::mutate(.p_rank = prio_rank_int) |>
    dplyr::filter(.data[[".is_act_diff"]]) |>
    dplyr::arrange(.data[[".p_rank"]], .data[["Intervention Category"]], .data[["Study ID"]]) |>
    dplyr::select(dplyr::all_of(keep_cols_chr))

  definite_diff_tb <- dplyr::filter(
    active_diff_tb,
    .data[["Priority"]] %in% c("High - Opposite verdict", "Medium - Boundary shift")
  )
  optional_diff_tb <- dplyr::filter(
    active_diff_tb,
    .data[["Priority"]] == "Optional check"
  )

  list(
    summary_counts_tb      = summary_counts_tb,
    verdict_matrix_tb      = verdict_matrix_tb,
    by_category_tb         = by_category_tb,
    definite_diff_tb       = definite_diff_tb,
    optional_diff_tb       = optional_diff_tb,
    active_diff_tb         = active_diff_tb,
    n_total_1L_int         = n_tot_1L,
    n_agreed_1L_int        = n_agr_1L,
    n_info_gap_1L_int      = n_gap_1L,
    n_definite_diff_1L_int = n_def_1L,
    n_optional_diff_1L_int = n_runc_1L,
    n_active_diff_1L_int   = n_act_1L,
    n_high_diff_1L_int     = n_opp_1L
  )
}

#' Build Active Intervention Menu Codebook Table
#'
#' Joins active menu items with high-quality source descriptions and standardised codebook fields.
#'
#' @param menu_tb Tibble of active intervention menu items.
#' @param source_hq_desc_tb Tibble of high-quality source intervention descriptions.
#' @param col_map_ls Named list mapping standardised intervention menu fields to raw input column names.
#' @param codebook_1L_chr Scalar character label identifying the codebook source.
#' @param sheet_1L_chr Scalar character string naming the source worksheet.
#'
#' @return Tibble containing the active intervention menu codebook.
#' @export
make_active_menu_codebook_tb <- function(menu_tb, source_hq_desc_tb, col_map_ls, codebook_1L_chr, sheet_1L_chr = "Notes & Codes") {
  full_codebook_tb <- transform_to_parse_codebook(codebook_1L_chr, sheet_1L_chr)

  supplemental_defs_tb <- tibble::tribble(
    ~Domain,             ~Code,                    ~Label,
    "Disorder",          "ADJUSTMENT",             "Adjustment disorder",
    "Disorder",          "AFFECTIVE",              "Affective disorders (mood, depressive, or bipolar spectrum disorders)",
    "Disorder",          "AGORAPHOBIA",            "Agoraphobia",
    "Disorder",          "INTERNALISING PROBLEMS", "Internalising problems (e.g., anxiety, depression, somatic or withdrawn symptoms in children and young people)",
    "Disorder",          "SEPARATION ANXIETY",     "Separation anxiety disorder",
    "Disorder",          "SOCIAL PHOBIA",          "Social phobia (social anxiety disorder)",
    "Severity",          "FE",                     "First episode or recent-onset (see FIRST EP)",
    "Severity",          "SUBCLINICAL",            "Subclinical / subthreshold symptoms without a formal clinical diagnosis (see SUBTHRESHOLD)",
    "Severity",          "UNDIAGNOSED",            "Undiagnosed population (elevated symptoms or risk without a formal clinical diagnosis)",
    "Intervention Type", "Brief",                  "Brief psychological therapy / brief structured intervention",
    "Intervention Type", "CAT",                    "Cognitive analytic therapy",
    "Intervention Type", "MBCT",                   "Mindfulness-based cognitive therapy",
    "Intervention Type", "MCBT",                   "Mindfulness-based cognitive therapy (MBCT)",
    "Intervention Type", "Mixed",                  "Mixed / multi-component psychological or psychosocial intervention",
    "Intervention Type", "PM",                     "Problem Management Plus (WHO brief psychological intervention)",
    "Intervention Type", "PP",                     "Positive psychology / psychodynamic psychotherapy",
    "Intervention Type", "TF-CBT",                 "Trauma-focused cognitive behavioural therapy"
  ) %>%
    dplyr::mutate(Code_Norm = stringr::str_to_upper(stringr::str_replace_all(.data[["Code"]], "[-_]+", " ")))

  known_norm_codes_chr <- unique(c(full_codebook_tb[["Code_Norm"]], supplemental_defs_tb[["Code_Norm"]]))
  raw_intv_type_vec    <- c(
    if (!is.na(col_map_ls[["intv_type"]])) source_hq_desc_tb[[col_map_ls[["intv_type"]]]] else character(),
    menu_tb[["Intervention_Type"]]
  )
  intv_type_codes_chr <- sort(unique(c("Mixed", get_base_menu_codes_chr(raw_intv_type_vec, known_norm_codes_chr))))

  active_base_tb <- tibble::tibble(
    Domain = c(
      rep("Intervention Type", length(intv_type_codes_chr)),
      rep("Disorder",          length(get_base_menu_codes_chr(menu_tb[["Disorder"]],   known_norm_codes_chr))),
      rep("Severity",          length(get_base_menu_codes_chr(menu_tb[["Severity"]],   known_norm_codes_chr))),
      rep("Population",        length(get_base_menu_codes_chr(menu_tb[["Population"]], known_norm_codes_chr)))
    ),
    Code = c(
      intv_type_codes_chr,
      get_base_menu_codes_chr(menu_tb[["Disorder"]],   known_norm_codes_chr),
      get_base_menu_codes_chr(menu_tb[["Severity"]],   known_norm_codes_chr),
      get_base_menu_codes_chr(menu_tb[["Population"]], known_norm_codes_chr)
    )
  ) %>%
    dplyr::mutate(Code_Norm = stringr::str_to_upper(stringr::str_replace_all(.data[["Code"]], "[-_]+", " ")))

  excel_any_domain_tb <- full_codebook_tb %>%
    dplyr::distinct(.data[["Code_Norm"]], .keep_all = TRUE) %>%
    dplyr::select("Code_Norm", Excel_Code_Any = "Code", Excel_Label_Any = "Label")

  active_base_tb %>%
    dplyr::left_join(
      dplyr::select(full_codebook_tb, "Domain", "Code_Norm", Excel_Code = "Code", Excel_Label = "Label"),
      by = c("Domain", "Code_Norm")
    ) %>%
    dplyr::left_join(excel_any_domain_tb, by = "Code_Norm") %>%
    dplyr::left_join(
      dplyr::select(supplemental_defs_tb, "Domain", "Code_Norm", Supp_Label = "Label"),
      by = c("Domain", "Code_Norm")
    ) %>%
    dplyr::transmute(
      Domain = .data[["Domain"]],
      Code   = dplyr::coalesce(.data[["Excel_Code"]], .data[["Excel_Code_Any"]], .data[["Code"]]),
      Label  = dplyr::coalesce(
        .data[["Excel_Label"]],
        .data[["Excel_Label_Any"]],
        .data[["Supp_Label"]],
        "\u2014 (Definition not found in codebook)"
      )
    ) %>%
    dplyr::distinct(.data[["Domain"]], .data[["Code"]], .keep_all = TRUE)
}

#' Flag active algorithm vs. reviewer contradictions (Report 2)
#'
#' Strictly skips escalated rows (CE_Needs_Escalation_lgl == TRUE) and NA
#' algorithmic classifications.
#'
#' @param cohort_ce_ls Output from make_cohort_ce_results_ls().
#' @param cohort_1L_chr "Australia" or "International".
#' @param aus_class_tb Required for Australia (ingested_ls$aus_classifications_tb).
#' @param algo_col_1L_chr Column holding pre-reviewer algorithmic verdict.
#' @param esc_col_1L_chr Column for holding escalation verdict.
#' @return Tibble of genuine active-algorithm vs. reviewer contradictions.
#' @export
make_algo_reviewer_diff_tb <- function(cohort_ce_ls,
                                       cohort_1L_chr,
                                       aus_class_tb = NULL,
                                       algo_col_1L_chr = "CE_Classification",
                                       esc_col_1L_chr = "CE_Needs_Escalation_lgl") {
  tb <- cohort_ce_ls$classified_tb
  norm_ce <- function(x) {
    s <- tolower(trimws(dplyr::coalesce(as.character(x), "")))
    dplyr::case_when(
      grepl("^yes\\b", s) | s == "ce"                    ~ "CE",
      grepl("^no\\b", s) | s %in% c("not ce", "non-ce") ~ "Not CE",
      grepl("margin", s)                                ~ "Marginally CE",
      s %in% c("uncertain", "?", "inconclusive")        ~ "Uncertain",
      TRUE                                              ~ NA_character_
    )
  }

  esc_lgl <- if (esc_col_1L_chr %in% names(tb)) {
    dplyr::coalesce(as.logical(tb[[esc_col_1L_chr]]), FALSE)
  } else {
    warning("Escalation column '", esc_col_1L_chr, "' not found; treating all rows as non-escalated.", call. = FALSE)
    rep(FALSE, nrow(tb))
  }

  # Keep ONLY active, non-escalated algorithmic judgments (also drops "Escalate" / NA via norm_ce)
  active_tb <- tb[!esc_lgl & !is.na(tb[[algo_col_1L_chr]]), , drop = FALSE] |>
    dplyr::mutate(.algo_norm = norm_ce(.data[[algo_col_1L_chr]])) |>
    dplyr::filter(!is.na(.data$.algo_norm))

  if (identical(cohort_1L_chr, "Australia")) {
    if (is.null(aus_class_tb)) {
      stop("aus_class_tb is required when cohort_1L_chr == 'Australia'.", call. = FALSE)
    }
    rev_tb <- aus_class_tb |>
      dplyr::transmute(
        Paper_id  = as.character(.data$paper_id),
        .rev_raw  = as.character(.data[["Cost-effective"]]),
        .rev_norm = norm_ce(.data[["Cost-effective"]])
      ) |>
      dplyr::group_by(.data$Paper_id) |>
      dplyr::summarise(
        Reviewer_Verdicts = paste(sort(unique(stats::na.omit(.data$.rev_norm))), collapse = ", "),
        .rev_list         = list(unique(stats::na.omit(.data$.rev_norm))),
        .groups = "drop"
      )

    algo_paper <- active_tb |>
      dplyr::group_by(.data$Paper_id) |>
      dplyr::summarise(
        Author_Year    = dplyr::first(dplyr::coalesce(.data$Author_Year, NA_character_)),
        Active_Algo    = paste(sort(unique(.data$.algo_norm)), collapse = ", "),
        .algo_list     = list(unique(.data$.algo_norm)),
        n_active_rows  = dplyr::n(),
        .groups = "drop"
      )

    # TRUE only if the reviewer workbook actually uses a "Marginally CE" label
    rev_has_marginal <- any(unlist(rev_tb$.rev_list) == "Marginally CE")

    return(
      dplyr::inner_join(algo_paper, rev_tb, by = "Paper_id") |>
        dplyr::rowwise() |>
        dplyr::mutate(
          .unmatched = list(setdiff(.data$.algo_list, .data$.rev_list)),
          Has_Unmatched_Algo = length(.data$.unmatched) > 0L,
          Hard_Flip = length(.data$.rev_list) > 0L && (
            ("CE" %in% .data$.algo_list && all(.data$.rev_list == "Not CE")) ||
              ("Not CE" %in% .data$.algo_list && all(.data$.rev_list == "CE")) ||
              ("Not CE" %in% .data$.algo_list && !("Not CE" %in% .data$.rev_list) &&
                 "CE" %in% .data$.rev_list)
          ),
          Schema_Label_Only = !rev_has_marginal &&
            identical(.data$.unmatched, "Marginally CE") &&
            ("CE" %in% .data$.rev_list)
        ) |>
        dplyr::ungroup() |>
        dplyr::filter(.data$Has_Unmatched_Algo) |>
        dplyr::transmute(
          Cohort             = cohort_1L_chr,
          Paper_id           = .data$Paper_id,
          Author_Year        = .data$Author_Year,
          Active_Algo        = .data$Active_Algo,
          Reviewer_Verdicts  = .data$Reviewer_Verdicts,
          n_active_rows      = .data$n_active_rows,
          Contradiction_Type = dplyr::case_when(
            .data$Hard_Flip         ~ "Hard_Flip_Or_Missing_NotCE",
            .data$Schema_Label_Only ~ "Schema_Label_Diff",
            TRUE                    ~ "Soft_Or_Label_Shift"
          )
        ) |>
        dplyr::arrange(.data$Contradiction_Type, .data$Paper_id)
    )
  }

  # International: check row-level against CE_Code_Reviewer
  if (!"CE_Code_Reviewer" %in% names(active_tb)) {
    warning("CE_Code_Reviewer not found in classified_tb; returning empty tibble.", call. = FALSE)
    return(tibble::tibble())
  }
  if (identical(algo_col_1L_chr, "CE_Classification")) {
    warning("In INTL, CE_Classification may mirror CE_Code_Reviewer; pass the pre-reviewer algorithmic column via algo_col_1L_chr if available.", call. = FALSE)
  }

  wta_re <- "per\\s*(qaly|daly)\\s*(lost|loss)\\b"
  non_util <- is.na(active_tb$Outcome_Measure) |
    !(toupper(trimws(as.character(active_tb$Outcome_Measure))) %in% c("QALY", "DALY"))

  diff_active <- active_tb |>
    dplyr::mutate(
      .rev_norm = norm_ce(.data$CE_Code_Reviewer),
      .is_wta   = grepl(wta_re, dplyr::coalesce(.data$Final_Result_Text, ""), ignore.case = TRUE),
      .non_util = non_util
    ) |>
    dplyr::filter(!is.na(.data$.rev_norm), .data$.algo_norm != .data$.rev_norm) |>
    dplyr::transmute(
      Cohort             = cohort_1L_chr,
      Paper_id           = as.character(.data$Paper_id),
      Author_Year        = as.character(dplyr::coalesce(.data$Author_Year, NA_character_)),
      Active_Algo        = .data$.algo_norm,
      Reviewer_Verdicts  = .data$.rev_norm,
      n_active_rows      = 1L,
      Contradiction_Type = dplyr::case_when(
        .data$.is_wta                                       ~ "Algorithm_WTA_Trap",
        .data$.algo_norm == "CE" & .data$.non_util          ~ "Algorithm_Non_Utility_Scale",
        (.data$.algo_norm == "CE" & .data$.rev_norm == "Not CE") |
          (.data$.algo_norm == "Not CE" & .data$.rev_norm == "CE") ~ "Hard_Flip",
        TRUE                                                ~ "Soft_Or_Label_Shift"
      )
    )

  # Also surface Dominant rows dropped as NA by the algorithm (catches 5477)
  na_dom <- tb[is.na(tb[[algo_col_1L_chr]]) &
                 dplyr::coalesce(tb$Cost_Effectiveness_Status, "") == "Dominant", , drop = FALSE]
  if (nrow(na_dom) > 0L) {
    na_dom_out <- na_dom |>
      dplyr::transmute(
        Cohort             = cohort_1L_chr,
        Paper_id           = as.character(.data$Paper_id),
        Author_Year        = as.character(dplyr::coalesce(.data$Author_Year, NA_character_)),
        Active_Algo        = "NA_Dropped",
        Reviewer_Verdicts  = norm_ce(.data$CE_Code_Reviewer),
        n_active_rows      = 1L,
        Contradiction_Type = "Algo_NA_On_Dominant"
      )
    diff_active <- dplyr::bind_rows(diff_active, na_dom_out)
  }
  diff_active
}

#' Build All Prevention First Summary Tables
#'
#' Generates multi-level summary tables across PF categories, subcategories, SPT codes, and population dimensions.
#'
#' @param classified_tb Tibble of cost-effectiveness evaluations containing `CE_Classification` and metadata columns.
#'
#' @return Named list of summary tibbles across Prevention First grouping hierarchies.
#' @export
make_all_pf_summaries_ls <- function(classified_tb) {
  exp_tb <- make_export_catalogue_tb(classified_tb)

  list(
    by_pf_cat = make_pf_summary_level_tb(exp_tb, c("PF_Category")),
    by_pf_subcat = make_pf_summary_level_tb(exp_tb, c("PF_Category", "Sub_Category")),
    by_pf_subcat_intervention = make_pf_summary_level_tb(exp_tb, c("PF_Category", "Sub_Category", "Intervention"))
  )
}

#' Generate Alphabetic Footnote Markers
#'
#' Creates sequential lowercase alphabetic footnote labels (`a`, `b`, ..., `z`, `aa`, ...).
#'
#' @param n_int Integer scalar or vector of counts.
#'
#' @return Character vector of length `n_int` containing alphabetic footnote labels.
#' @export
make_alpha_footnote_labels_chr <- function(n_int) {
  if (n_int <= 0L) return(character(0L))
  vapply(seq_len(n_int), function(idx) {
    k <- idx
    chars <- character(0L)
    while (k > 0L) {
      rem <- (k - 1L) %% 26L
      chars <- c(letters[rem + 1L], chars)
      k <- (k - 1L) %/% 26L
    }
    paste0(chars, collapse = "")
  }, character(1L))
}

#' Make Tab 4 CE Assessment Check table
#' @param base_tb Reviewer base tibble.
#' @param prio_subset_lbl_1L_chr Optional display header for priority-perspective subset column.
#' @return Reviewer-facing CE verification tibble (retains `Record_Tier_Key` for tier filtering).
#' @export
make_ce_check_tb <- function(base_tb, prio_subset_lbl_1L_chr = NULL) {
  stat_ord <- c(
    "Action: Check disagreement",
    "Action: Check negative ICER sign",
    "Action: Confirm outcome unit",
    "Verify in paper (no CI extracted)",
    "ROI > 1 (judgement call)",
    "Natural-unit result (judgement call)",
    "Not scored (missing / not reported)",
    "Agreed"
  )

  ord_tb <- base_tb |>
    dplyr::mutate(.sord = dplyr::coalesce(match(.data[["Review_Status"]], stat_ord), 99L)) |>
    dplyr::arrange(.data[[".sord"]], .data[["Author_Year"]], .data[["Sheet_Row"]])

  out_tb <- dplyr::transmute(
    ord_tb,
    `Review Status`                            = .data[["Review_Status"]],
    `Author / Year`                            = .data[["Author_Year"]],
    `Study ID`                                 = .data[["Study_ID"]],
    `Comparison (Intervention vs. Comparator)` = .data[["Comparison"]],
    `Perspective`                              = .data[["Perspective"]],
    `Time Horizon`                             = .data[["Time_Horizon"]],
    `Outcome / Metric`                         = .data[["Outcome_Metric"]],
    `Extracted Result`                         = .data[["Extracted_Result"]],
    `Reviewer Verdict`                         = .data[["Reviewer_Verdict"]],
    `Auto Verdict`                             = .data[["Auto_Verdict"]],
    `Why Flagged / Rule Basis`                 = .data[["Why_Flagged"]],
    `Original Summary Cell`                    = .data[["Source_Extract"]],
    `Sheet Row`                                = .data[["Sheet_Row"]],
    `Primary (1/Interv)`                       = .data[["Interv_View_Lbl"]],
    `Primary (1/Comp)`                         = .data[["Primary_View_Lbl"]],
    `In Priority Set`                          = .data[["Priority_View_Lbl"]],
    Record_Tier_Key                            = .data[["Record_Tier_Key"]]
  )
  add_optional_prio_col_tb(out_tb, ord_tb, prio_subset_lbl_1L_chr)
}


#' Summarise Cost-Effectiveness Classifications
#'
#' Aggregates comparison and paper counts by `CE_Classification`.
#'
#' @param classified_tb Tibble of cost-effectiveness evaluations containing `CE_Classification` and metadata columns.
#'
#' @return Tibble summarising counts and percentages per classification tier.
#' @export
make_ce_classification_summary_tb <- function(classified_tb) {
  classified_tb %>%
    dplyr::count(
      .data$CE_Classification,
      .data$CE_Needs_Escalation_lgl,
      name = "n_rows"
    ) %>%
    dplyr::mutate(
      pct_dbl = round(100 * .data$n_rows / sum(.data$n_rows), 1)
    ) %>%
    dplyr::arrange(dplyr::desc(.data$n_rows))
}

#' Prepare Harmonised Data for Cost-Effectiveness Classification
#'
#' Standardises numeric columns, outcome signs, and helper fields required by the Section A-D classification rules.
#'
#' @param data_tb Tibble of cost-effectiveness comparisons to summarise or prepare.
#'
#' @return Tibble ready for sequential cost-effectiveness rule classification.
#' @export
make_ce_ready_input_tb <- function(data_tb) {
  country_chr <- stringr::str_to_lower(stringr::str_trim(
    dplyr::coalesce(get_vec_typed(data_tb, "Country", "character"), "")
  ))
  curr_chr <- stringr::str_to_upper(stringr::str_trim(
    dplyr::coalesce(get_vec_typed(data_tb, "Source_Currency", "character"), "")
  ))

  # International = any study whose Country is present and not Australia
  is_intl_lgl <- dplyr::case_when(
    nzchar(country_chr) ~ !stringr::str_detect(country_chr, "\\baustralia\\b"),
    nzchar(curr_chr)    ~ curr_chr != "AUD",
    TRUE                ~ FALSE
  )

  res_txt_chr <- get_optional_vec(data_tb, c("Final_Result_Text", "Result_Text"), "character")
  if (is.null(res_txt_chr) || length(res_txt_chr) != nrow(data_tb)) {
    res_txt_chr <- rep("", nrow(data_tb))
  }
  sw_inc_c_dbl <- get_optional_vec(data_tb, "Incremental_Cost", "numeric")
  sw_inc_o_dbl <- get_optional_vec(data_tb, "Incremental_Outcome", "numeric")
  sw_raw_lgl   <- get_optional_vec(data_tb, c("SW_Quadrant", "SW_Quadrant_lgl"), "logical")
  sw_quad_lgl  <- get_sw_quadrant_lgl(
    text_chr     = res_txt_chr,
    inc_cost_dbl = sw_inc_c_dbl,
    inc_out_dbl  = sw_inc_o_dbl,
    sw_flag_lgl  = sw_raw_lgl
  )

  data_tb %>%
    dplyr::mutate(
      Is_International = dplyr::coalesce(get_vec_typed(., "Is_International", "logical"), is_intl_lgl),
      CE_Probability = get_vec_typed(., "CE_Probability", "numeric"),
      Study_WTP_AUD = get_vec_typed(., "Study_WTP_AUD", "numeric"),
      Converted_WTP_AUD = get_vec_typed(., "Converted_WTP_AUD", "numeric"),
      SW_Quadrant = sw_quad_lgl,
      Cost_P_Value = get_vec_typed(., "Cost_P_Value", "numeric"),
      Outcome_P_Value = get_vec_typed(., "Outcome_P_Value", "numeric")
    )
}

#' Compare Summary and Extended Cost-Effectiveness Results
#'
#' Aligns Stage 1 Summary cost-effectiveness estimates with Extended sheet values to detect concordance or discrepancies.
#'
#' @param master_tb Tibble of Stage 1 master cost-effectiveness evaluations.
#' @param extended_ce_tb Tibble of cost-effectiveness results extracted from the Extended sheet.
#' @param rel_tol_dbl Numeric scalar relative tolerance used when comparing Summary and Extended numeric values.
#'
#' @return Tibble comparing Summary and Extended cost-effectiveness point estimates and statuses.
#' @export
make_ce_source_comparison_tb <- function(
    master_tb,
    extended_ce_tb,
    rel_tol_dbl = 0.01
) {
  master_prep_tb <- master_tb %>%
    dplyr::mutate(
      .row_id_int = dplyr::row_number(),
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      Master_Comp_Key = dplyr::if_else(
        !is.na(.data$Final_Intervention) & !is.na(.data$Final_Comparator) &
          stringr::str_squish(.data$Final_Intervention) != "" &
          stringr::str_squish(.data$Final_Comparator) != "",
        paste(
          stringr::str_squish(stringr::str_to_lower(.data$Final_Intervention)),
          "vs",
          stringr::str_squish(stringr::str_to_lower(.data$Final_Comparator))
        ),
        NA_character_
      )
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(
      Master_Slice_Seq_Int = dplyr::row_number(),
      Master_Slice_N_Int = dplyr::n()
    ) %>%
    dplyr::ungroup()

  ext_prep_tb <- extended_ce_tb %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Ext_Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Ext_Time_Horizon, "__NA__")
    )

  label_matched_pairs_tb <- dplyr::inner_join(
    master_prep_tb %>% dplyr::filter(!is.na(.data$Master_Comp_Key)),
    ext_prep_tb %>% dplyr::filter(!is.na(.data$Ext_Comp_Key)),
    by = c("Paper_id", ".persp_key", ".horiz_key", "Master_Comp_Key" = "Ext_Comp_Key"),
    relationship = "many-to-many"
  ) %>%
    dplyr::group_by(.data$.row_id_int) %>%
    dplyr::slice(1L) %>%
    dplyr::ungroup()

  used_master_ids_int <- label_matched_pairs_tb$.row_id_int
  used_ext_keys_df <- label_matched_pairs_tb %>%
    dplyr::select("Paper_id", ".persp_key", ".horiz_key", "Ext_Slice_Seq_Int") %>%
    dplyr::distinct()

  rem_master_tb <- master_prep_tb %>%
    dplyr::filter(!.data$.row_id_int %in% used_master_ids_int) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(Fallback_Seq_Int = dplyr::row_number()) %>%
    dplyr::ungroup()

  rem_ext_tb <- ext_prep_tb %>%
    dplyr::anti_join(
      used_ext_keys_df,
      by = c("Paper_id", ".persp_key", ".horiz_key", "Ext_Slice_Seq_Int")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(Fallback_Seq_Int = dplyr::row_number()) %>%
    dplyr::ungroup()

  dplyr::bind_rows(
    label_matched_pairs_tb,
    dplyr::full_join(
      rem_master_tb,
      rem_ext_tb,
      by = c("Paper_id", ".persp_key", ".horiz_key", "Fallback_Seq_Int")
    ) %>%
      dplyr::select(-"Fallback_Seq_Int")
  ) %>%
    dplyr::mutate(
      Perspective = dplyr::coalesce(.data$Perspective, .data$Ext_Perspective),
      Time_Horizon = dplyr::coalesce(.data$Time_Horizon, .data$Ext_Time_Horizon),
      has_sum_lgl = !is.na(.data$Cost_Effectiveness_Value) |
        (!is.na(.data$Cost_Effectiveness_Status) & .data$Cost_Effectiveness_Status != ""),
      has_ext_lgl = !is.na(.data$Ext_CE_Value) |
        (!is.na(.data$Ext_CE_Status) & .data$Ext_CE_Status != "Other"),
      rel_diff_dbl = dplyr::if_else(
        !is.na(.data$Cost_Effectiveness_Value) & !is.na(.data$Ext_CE_Value) &
          pmax(abs(.data$Cost_Effectiveness_Value), abs(.data$Ext_CE_Value), na.rm = TRUE) > 0,
        abs(.data$Cost_Effectiveness_Value - .data$Ext_CE_Value) /
          pmax(abs(.data$Cost_Effectiveness_Value), abs(.data$Ext_CE_Value), na.rm = TRUE),
        NA_real_
      ),
      Source_Comparison_Status = dplyr::case_when(
        !is.na(.data$Master_Slice_N_Int) & !is.na(.data$Ext_Slice_N_Int) &
          .data$Master_Slice_N_Int != .data$Ext_Slice_N_Int ~ "Comparison_Count_Mismatch",
        .data$has_sum_lgl & !.data$has_ext_lgl ~ "Summary_Only",
        !.data$has_sum_lgl & .data$has_ext_lgl ~ "Extended_Only",
        !.data$has_sum_lgl & !.data$has_ext_lgl ~ "Neither_Parsed",
        (!is.na(.data$Cost_Effectiveness_Value) != !is.na(.data$Ext_CE_Value)) |
          (!is.na(.data$Cost_Effectiveness_Value) & !is.na(.data$Ext_CE_Value) &
             (is.na(.data$rel_diff_dbl) | .data$rel_diff_dbl > rel_tol_dbl)) ~ "Numeric_Conflict",
        dplyr::coalesce(.data$Cost_Effectiveness_Status, "") !=
          dplyr::coalesce(.data$Ext_CE_Status, "") ~ "Status_Conflict",
        TRUE ~ "Aligned"
      )
    ) %>%
    dplyr::select(
      -".row_id_int",
      -".persp_key",
      -".horiz_key",
      -"Master_Comp_Key",
      -"Master_Slice_Seq_Int",
      -"Ext_Slice_Seq_Int",
      -"has_sum_lgl",
      -"has_ext_lgl",
      -"rel_diff_dbl"
    ) %>%
    dplyr::arrange(
      dplyr::desc(
        .data$Source_Comparison_Status %in%
          c("Numeric_Conflict", "Status_Conflict", "Comparison_Count_Mismatch")
      ),
      .data$Paper_id,
      .data$Perspective,
      .data$Time_Horizon
    )
}

#' Build High-Level Cost-Effectiveness Summary Table
#'
#' Computes overall paper and comparison counts across conclusive and uncertain cost-effectiveness outcomes.
#'
#' @param classified_tb Tibble of cost-effectiveness evaluations containing `CE_Classification` and metadata columns.
#'
#' @return Tibble summarising aggregate cost-effectiveness counts and proportions.
#' @export
make_ce_summary_tb <- function(classified_tb) {
  classified_tb %>%
    dplyr::count(.data$CE_Classification, .data$CE_Needs_Escalation_lgl, name = "n_rows") %>%
    dplyr::mutate(pct_dbl = round(100 * .data$n_rows / sum(.data$n_rows), 1)) %>%
    dplyr::arrange(dplyr::desc(.data$n_rows))
}

#' Make unified change-history audit table by diffing current vs. prior locked classified_tb
#' @param curr_tb Current locked `classified_tb`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param prev_obj Optional prior baseline list (containing `classified_tb`) or tibble.
#' @param extra_changes_tb Optional project-supplied manual change log tibble.
#' @param gt_high_not_ce_1L_lgl Logical; passed to `add_official_ce_qa_tb()`.
#' @param t_low_1L Lower WTP threshold.
#' @param t_high_1L Upper WTP threshold.
#' @param prob_cut_1L Minimum CE probability cut-off.
#' @param currency_sym_1L_chr Currency display symbol.
#' @param roi_judgement_lbl_1L_chr Verdict string for ROI/BCR > 1 without CI/probability.
#' @param verdict_short_map_chr Optional short verdict map.
#' @return Plain-English change log tibble covering both recovered rows and verdict realignments.
#' @export
make_change_history_tb <- function(curr_tb,
                                   author_year_tb,
                                   prev_obj                 = NULL,
                                   extra_changes_tb         = NULL,
                                   gt_high_not_ce_1L_lgl    = FALSE,
                                   t_low_1L                 = 64000,
                                   t_high_1L                = 96000,
                                   prob_cut_1L              = 0.60,
                                   currency_sym_1L_chr      = paste0("A", intToUtf8(36L)),
                                   roi_judgement_lbl_1L_chr = "ROI > 1 (Judgement call)",
                                   verdict_short_map_chr    = c(
                                     "read paper and make judgement call" = "ROI > 1 (Judgement call)"
                                   )) {
  if (is.null(prev_obj)) {
    return(if (!is.null(extra_changes_tb) && is.data.frame(extra_changes_tb)) extra_changes_tb else dplyr::tibble())
  }

  prev_tb <- if (is.list(prev_obj) && "classified_tb" %in% names(prev_obj)) {
    prev_obj[["classified_tb"]]
  } else {
    prev_obj
  }
  if (!is.data.frame(prev_tb) || nrow(prev_tb) == 0L) {
    return(if (!is.null(extra_changes_tb) && is.data.frame(extra_changes_tb)) extra_changes_tb else dplyr::tibble())
  }

  curr_qa <- add_official_ce_qa_tb(
    curr_tb,
    gt_high_not_ce_1L_lgl    = gt_high_not_ce_1L_lgl,
    t_low_1L                 = t_low_1L,
    t_high_1L                = t_high_1L,
    prob_cut_1L              = prob_cut_1L,
    currency_sym_1L_chr      = currency_sym_1L_chr,
    roi_judgement_lbl_1L_chr = roi_judgement_lbl_1L_chr
  )
  curr_k <- transform_row_key_tb(curr_qa)
  prev_k <- transform_row_key_tb(prev_tb)

  out_list <- list()

  rec_tb <- dplyr::anti_join(curr_k, prev_k, by = c(".k", ".kd"))
  if (nrow(rec_tb) > 0L) {
    sr_v <- get_safe_col_chr(rec_tb, ".summary_row_id")
    ro_v <- get_safe_col_chr(rec_tb, ".src_row_ord")
    out_list[["recovered"]] <- dplyr::tibble(
      `Change Type`                              = "Recovered Row",
      Study_ID                                   = as.character(rec_tb[["Paper_id"]]),
      `Comparison (Intervention vs. Comparator)` = transform_comparison_chr(get_safe_col_chr(rec_tb, "Final_Intervention"), get_safe_col_chr(rec_tb, "Final_Comparator")),
      `Perspective`                              = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_tb, "Perspective")),  "Unspecified"),
      `Time Horizon`                             = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_tb, "Time_Horizon")), "Not stated"),
      `Extracted Result`                         = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(rec_tb, "Final_Result_Text")), "(blank)"),
      `Previous Verdict`                         = "(not in prior lock)",
      `Updated Verdict`                          = transform_verdict_label_chr(get_safe_col_chr(rec_tb, "CE_Code_Reviewer"), short_lgl = FALSE, verdict_short_map_chr = verdict_short_map_chr),
      `Auto Verdict`                             = transform_verdict_label_chr(get_safe_col_chr(rec_tb, "CE_Algo_Fixed"),    short_lgl = TRUE,  verdict_short_map_chr = verdict_short_map_chr),
      `Review Status`                            = dplyr::coalesce(get_safe_col_chr(rec_tb, "CE_Review_Status"), "Not scored (missing / not reported)"),
      `Plain Explanation`                        = "Row restored into the locked dataset relative to the prior baseline.",
      `Sheet Row`                                = ifelse(!is.na(ro_v) & nzchar(ro_v), paste0("Row ", sr_v, " (#", ro_v, ")"), paste0("Row ", sr_v))
    )
  }

  if ("CE_Code_Reviewer" %in% names(curr_k) && "CE_Code_Reviewer" %in% names(prev_k)) {
    j_tb <- dplyr::inner_join(
      dplyr::transmute(prev_k, .k = .data[[".k"]], .kd = .data[[".kd"]], Prev_V = as.character(.data[["CE_Code_Reviewer"]])),
      dplyr::mutate(curr_k, Curr_V = as.character(.data[["CE_Code_Reviewer"]])),
      by = c(".k", ".kd")
    )
    f_tb <- dplyr::filter(j_tb, dplyr::coalesce(.data[["Prev_V"]], "<NA>") != dplyr::coalesce(.data[["Curr_V"]], "<NA>"))
    if (nrow(f_tb) > 0L) {
      sr_v <- get_safe_col_chr(f_tb, ".summary_row_id")
      ro_v <- get_safe_col_chr(f_tb, ".src_row_ord")
      out_list[["realigned"]] <- dplyr::tibble(
        `Change Type`                              = "Verdict Realigned",
        Study_ID                                   = as.character(f_tb[["Paper_id"]]),
        `Comparison (Intervention vs. Comparator)` = transform_comparison_chr(get_safe_col_chr(f_tb, "Final_Intervention"), get_safe_col_chr(f_tb, "Final_Comparator")),
        `Perspective`                              = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Perspective")),  "Unspecified"),
        `Time Horizon`                             = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Time_Horizon")), "Not stated"),
        `Extracted Result`                         = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(f_tb, "Final_Result_Text")), "(blank)"),
        `Previous Verdict`                         = transform_verdict_label_chr(f_tb[["Prev_V"]], short_lgl = FALSE, verdict_short_map_chr = verdict_short_map_chr),
        `Updated Verdict`                          = transform_verdict_label_chr(f_tb[["Curr_V"]], short_lgl = FALSE, verdict_short_map_chr = verdict_short_map_chr),
        `Auto Verdict`                             = transform_verdict_label_chr(get_safe_col_chr(f_tb, "CE_Algo_Fixed"), short_lgl = TRUE, verdict_short_map_chr = verdict_short_map_chr),
        `Review Status`                            = dplyr::coalesce(get_safe_col_chr(f_tb, "CE_Review_Status"), "Not scored (missing / not reported)"),
        `Plain Explanation`                        = "Reviewer verdict updated relative to the prior locked baseline.",
        `Sheet Row`                                = ifelse(!is.na(ro_v) & nzchar(ro_v), paste0("Row ", sr_v, " (#", ro_v, ")"), paste0("Row ", sr_v))
      )
    }
  }

  if (!is.null(extra_changes_tb) && is.data.frame(extra_changes_tb) && nrow(extra_changes_tb) > 0L) {
    out_list[["extra"]] <- extra_changes_tb
  }
  if (length(out_list) == 0L) return(dplyr::tibble())

  dplyr::bind_rows(out_list) |>
    dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
    dplyr::mutate(Author_Year = dplyr::coalesce(.data[["Author_Year"]], paste0("Study ", .data[["Study_ID"]]))) |>
    dplyr::select(
      "Change Type", `Author / Year` = "Author_Year", `Study ID` = "Study_ID",
      "Comparison (Intervention vs. Comparator)", "Perspective", "Time Horizon",
      "Extracted Result", "Previous Verdict", "Updated Verdict", "Auto Verdict",
      "Review Status", "Plain Explanation", "Sheet Row"
    ) |>
    dplyr::arrange(.data[["Change Type"]], .data[["Author / Year"]], .data[["Sheet Row"]])
}

#' Clean Study Classification Metadata Table
#'
#' Normalises intervention, population, age, severity, and disorder classification metadata for joining.
#'
#' @param class_meta_tb Tibble of raw classification metadata linking papers and interventions to PF categories, SPT codes, and population attributes.
#'
#' @return Cleaned classification metadata tibble.
#' @export
make_clean_class_meta_tb <- function(class_meta_tb) {
  stopifnot(is.data.frame(class_meta_tb))

  id_raw <- if ("Paper_id" %in% names(class_meta_tb)) {
    class_meta_tb[["Paper_id"]]
  } else if ("paper_id" %in% names(class_meta_tb)) {
    class_meta_tb[["paper_id"]]
  } else {
    stop("`class_meta_tb` must contain `Paper_id` or `paper_id`.", call. = FALSE)
  }

  class_meta_tb %>%
    dplyr::mutate(
      Paper_id = stringr::str_trim(as.character(id_raw)),
      .inter_clean = make_clean_inter_txt(get_vec_typed(., "Intervention description", "character"))
    ) %>%
    dplyr::rename(
      dplyr::any_of(c(
        Class_PF_Category        = "PF category",
        Class_Author_Year        = "Lead author, Year",
        Class_N_Interventions    = "No. of interventions being tested in the single paper (excludes comparators)",
        Class_Country            = "Country",
        Class_Intervention_Desc  = "Intervention description",
        Class_SPT_Code           = "SPT code",
        Class_Format_A           = "Format A - delivery modality",
        Class_Format_B           = "Format B - delivery arrangement",
        Class_Deliverer          = "Intervention deliverer",
        Class_Comparator         = "Comparator",
        Class_Pop_Age_Code       = "Population age code",
        Class_Pop_Other_Code     = "Population other code",
        Class_Severity_Code      = "Severity code",
        Class_Disorder_Code      = "Disorder code",
        Class_Cost_Effective_Raw = "Cost-effective",
        Class_Quality_Raw        = "Quality",
        Class_Flag               = "Flag",
        Class_Population         = "Population"
      ))
    ) %>%
    dplyr::select(-dplyr::any_of("paper_id")) %>%
    dplyr::distinct()
}

#' Clean Intervention Description Strings
#'
#' Normalises whitespace, punctuation, and bracketed prefixes in intervention text labels.
#'
#' @param x_chr Character vector of raw intervention text strings to clean and normalise.
#'
#' @return Character vector of cleaned intervention labels.
#' @export
make_clean_inter_txt <- function(x_chr) {
  x_chr %>%
    dplyr::coalesce("") %>%
    as.character() %>%
    stringr::str_replace_all("[\\r\\n\\t]+", " ") %>%
    stringr::str_replace_all("^\\s*\\d+\\s*[\\.)]\\s*", "") %>%
    stringr::str_to_lower() %>%
    stringr::str_squish()
}

#' Make tier switcher pill bar for Overview confusion-matrix heatmaps
#' @param panels_meta_ls List of panel lists, each with `id`, `label`, and `active` (`TRUE`/`FALSE`).
#' @return `htmltools::tags$div` pill switcher bar.
#' @export
make_cm_switcher_html <- function(panels_meta_ls) {
  btns <- lapply(panels_meta_ls, function(pm) {
    cls <- if (isTRUE(pm[["active"]])) "vr-pill active" else "vr-pill"
    pid <- as.character(pm[["id"]])
    htmltools::tags[["button"]](
      type    = "button",
      class   = cls,
      onclick = sprintf("window.valSwitchCmPanel(this, %s)", as.character(jsonlite::toJSON(pid, auto_unbox = TRUE))),
      as.character(pm[["label"]])
    )
  })
  htmltools::tags[["div"]](
    class = "vr-filter-bar vr-cm-switcher-block",
    htmltools::tags[["span"]](class = "vr-filter-label", "Confusion matrix tier:"),
    btns
  )
}

#' Build Cohort Cost-Effectiveness Results Bundle
#'
#' Runs cleaning, classification, summary aggregation, and optional HTML export for a single study cohort.
#'
#' @param cohort_1L_chr Scalar character string naming the target cohort (e.g., `"Australia"` or `"International"`).
#' @param ingested_ls Named list of ingested EAG workbook sheets and metadata.
#' @param export_html_1L_lgl Logical scalar; whether to write standalone HTML tables for the cohort bundle.
#' @param grain_cols_chr Character vector specifying the columns that define the grain the represent a unique strata.
#' @param perspective_priority_chr Perspective priority sequence.
#' @param exclude_interventions_chr Character vector of intervention labels or
#'   prefixes to exclude, or `NULL` / `character(0)` to exclude none. Defaults
#'   to `character(0)` (no interventions excluded by default).
#' @param exclude_neuromod_1L_lgl Logical scalar; if `TRUE`, excludes
#'   neuromodulation arms (matching regex terms across `Final_Intervention` and
#'   `Class_SPT_Code`, plus International `Intervention_Description_Code ==
#'   "Neuromodulation"`). Defaults to `FALSE`.
#' @param exclude_med_proc_1L_lgl Logical scalar; if `TRUE`, excludes sole
#'   `"Medications and procedures (out of scope)"` rows, strips that label from
#'   multi-category `Class_PF_Category` strings, and excludes pharmacotherapy
#'   arms (`pharmacotherapy`, `sertraline`, `esketamine`, `ketamine`). Defaults
#'   to `FALSE`.
#' @param exclude_qa_pattern_1L_chr Pattern defining QA flags that trigger record exclusions.
#' @param exclude_conv_statuses_chr Character vector of `conversion_audit_tb`
#'   `Audit_Status` values triggering record exclusions, or `NULL` (default) to
#'   use the pipeline default (`c("Implausible_Conversion", "Minor_Source_Diff")`).
#'   Pass `character(0)` to disable conversion-audit exclusions.
#' @param include_reviewer_ce_1L_lgl Logical, use reviewer assessments of cost-effectiveness where available,
#' @param reviewer_ce_cols_chr Character vector specifying the columns that define reviewer assessments of cost-effectiveness.
#' @param allow_ce_only_lgl Logical scalar; if `TRUE` (default), retains rows
#'   with any cost-effectiveness value, status, or reviewer code even when
#'   incremental cost/outcome fields are missing. If `FALSE`, restricts to rows
#'   with a complete cost-outcome-CE trio or `Dominant`/`Dominated` status.
#' @param ee_exclusive_chr Character vector of row-level economic evaluation (EE)
#'   types where at most one type may remain per comparison (e.g.,
#'   `c("CUA", "CBA")`), or `NULL` (default) to skip EE-type deduplication.
#'   Evaluated via [make_ee_type_filter_ls()].
#' @param ee_priority_chr Character vector ranking preferred EE types when
#'   multiple entries from `ee_exclusive_chr` appear in the same comparison
#'   (default `c("CUA", "CBA", "CEA")`).
#' @param treat_nb_as_cba_1L_lgl Logical scalar; if `TRUE` (default), maps
#'   net-benefit rows (`INMB`/`NMB`, detailed type `"NB"`) to `"CBA"` when
#'   evaluating `ee_exclusive_chr`.
#' @param inherit_dom_cua_1L_chr Character scalar specifying the scope
#'   (`"paper"`, `"summary_row"`, or `"none"`; default `"paper"`) over which unlabelled
#'   `Dominant`/`Dominated` ICER rows (`"ICER_Unk"`) inherit `"CUA"` when a
#'   `CUA` row is present.
#' @param dedup_within_cba_1L_lgl Logical scalar; if `TRUE`, retains only the
#'   highest-priority statistic type among surviving `CBA`/`NB` rows per
#'   comparison using [add_ee_type_cols()]'s default `cba_stat_priority_chr`
#'   (`c("INMB", "NMB", "BCR", "ROI")`). Default is `FALSE`.
#' @param aus_summary_file_1L_chr Name of file with Australian summary input data.
#' @param aus_summary_sheet_1L_chr Name of sheet (if any) of excel workbook containing Australian summary input data.
#' @param aus_extended_file_1L_chr Name of file with Australian extended input data.
#' @param aus_extended_sheet_1L_chr Name of sheet (if any) of excel workbook containing Australian extended input data.
#'
#' @return Named list containing `cfg_ls`, `pipe_ls`, `clean_tb`,
#'   `classified_tb`, `summary_tb`, `html_path_1L`, `qa_audit_ls`
#'   (International only; otherwise `NULL`), and `ee_dropped_tb` (tibble of
#'   rows removed by [make_ee_type_filter_ls()], or `NULL` when
#'   `ee_exclusive_chr` is `NULL`).
#' @export
make_cohort_ce_results_ls <- function(
    cohort_1L_chr,
    ingested_ls,
    export_html_1L_lgl          = (cohort_1L_chr == "Australia"),
    grain_cols_chr              = NULL,
    perspective_priority_chr    = c("Healthcare", "Payer", "Societal"),
    exclude_interventions_chr   = character(0),
    exclude_neuromod_1L_lgl     = FALSE,
    exclude_med_proc_1L_lgl     = FALSE,
    exclude_qa_pattern_1L_chr   = NULL,
    exclude_conv_statuses_chr   = NULL,
    include_reviewer_ce_1L_lgl  = TRUE,
    reviewer_ce_cols_chr        = c("CE_Code_Raw", "CE_Effective_Raw"),
    allow_ce_only_lgl           = TRUE,
    ee_exclusive_chr            = NULL,
    ee_priority_chr             = c("CUA", "CBA", "CEA"),
    treat_nb_as_cba_1L_lgl      = TRUE,
    inherit_dom_cua_1L_chr      = "paper",
    dedup_within_cba_1L_lgl     = FALSE,
    aus_summary_file_1L_chr     = "Consolidated DE_QA_AUS_30102026.xlsx",
    aus_summary_sheet_1L_chr    = "Sum Tab Interv Reclass", #"Sum Table by interven (Cleaned)",
    aus_extended_file_1L_chr    = "DE_extended_TEMP_realigned.rds",    #"Consolidated DE_QA_AUS_30102026.xlsx",
    aus_extended_sheet_1L_chr   = NA_character_#"Extract DE"
) {
  paths_ls <- ingested_ls[["paths_ls"]]
  if (!is.logical(exclude_neuromod_1L_lgl) ||
      length(exclude_neuromod_1L_lgl) != 1L ||
      is.na(exclude_neuromod_1L_lgl)) {
    stop("`exclude_neuromod_1L_lgl` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(exclude_med_proc_1L_lgl) ||
      length(exclude_med_proc_1L_lgl) != 1L ||
      is.na(exclude_med_proc_1L_lgl)) {
    stop("`exclude_med_proc_1L_lgl` must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.null(exclude_interventions_chr) && !is.character(exclude_interventions_chr)) {
    stop("`exclude_interventions_chr` must be a character vector or NULL.", call. = FALSE)
  }
  eff_exclude_int_chr <- if (is.null(exclude_interventions_chr)) {
    character(0)
  } else {
    unique(exclude_interventions_chr[
      !is.na(exclude_interventions_chr) & nzchar(trimws(exclude_interventions_chr))
    ])
  }

  if (!is.null(exclude_qa_pattern_1L_chr) &&
      (!is.character(exclude_qa_pattern_1L_chr) || length(exclude_qa_pattern_1L_chr) != 1L)) {
    stop("`exclude_qa_pattern_1L_chr` must be a single character string (or NA_character_) or NULL.", call. = FALSE)
  }

  if (!is.logical(include_reviewer_ce_1L_lgl) ||
      length(include_reviewer_ce_1L_lgl) != 1L ||
      is.na(include_reviewer_ce_1L_lgl)) {
    stop("`include_reviewer_ce_1L_lgl` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(allow_ce_only_lgl) || length(allow_ce_only_lgl) != 1L || is.na(allow_ce_only_lgl)) {
    stop("`allow_ce_only_lgl` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(reviewer_ce_cols_chr) && !is.character(reviewer_ce_cols_chr)) {
    stop("`reviewer_ce_cols_chr` must be a character vector or NULL.", call. = FALSE)
  }
  eff_reviewer_cols_chr <- if (is.null(reviewer_ce_cols_chr)) {
    character(0)
  } else {
    unique(reviewer_ce_cols_chr[
      !is.na(reviewer_ce_cols_chr) & nzchar(trimws(reviewer_ce_cols_chr))
    ])
  }
  target_rev_chr <- unique(c(eff_reviewer_cols_chr, "CE_Code_Reviewer"))

  if (cohort_1L_chr == "Australia") {
    vc_args_ls <- list(
      batch_id_1L_chr           = "37_aus_baseline",
      input_dir_1L_chr          = paths_ls[["input_dir_1L"]],
      output_dir_1L_chr         = paths_ls[["aus_out_dir_1L"]],
      file_names_chr            = c(
        summary  = aus_summary_file_1L_chr,
        extended = aus_extended_file_1L_chr
      ),
      sheet_names_chr           = c(
        summary  = aus_summary_sheet_1L_chr,
        extended = aus_extended_sheet_1L_chr
      ),
      macro_cache_path_1L_chr   = paths_ls[["macro_cache_1L"]],
      qa_overrides_tb           = ingested_ls[["qa_overrides_37_tb"]],
      exclude_interventions_chr = eff_exclude_int_chr,
      allow_ce_only_lgl = allow_ce_only_lgl
    )
    if (!is.null(exclude_qa_pattern_1L_chr)) {
      vc_args_ls[["exclude_qa_pattern_1L_chr"]] <- exclude_qa_pattern_1L_chr
    }
    if (!is.null(exclude_conv_statuses_chr)) {
      vc_args_ls[["exclude_conv_statuses_chr"]] <- exclude_conv_statuses_chr
    }
    cfg_ls <- do.call(make_vc_pipeline_config_ls, vc_args_ls)

    raw_ls <- get_raw_ce_inputs_ls(cfg_ls)

    aus_passthrough_ls <- list(
      summary  = c("Quality"),
      extended = c("Cost-effective", "Type_of_EE", "No. intervention evaluated")
    )
    if (include_reviewer_ce_1L_lgl) {
      rev_sum_chr <- if (!is.null(raw_ls[["summary"]])) {
        intersect(target_rev_chr, names(raw_ls[["summary"]]))
      } else {
        character(0)
      }
      rev_ext_chr <- if (!is.null(raw_ls[["extended"]])) {
        intersect(target_rev_chr, names(raw_ls[["extended"]]))
      } else {
        character(0)
      }
      aus_passthrough_ls[["summary"]]  <- unique(c(aus_passthrough_ls[["summary"]], rev_sum_chr))
      aus_passthrough_ls[["extended"]] <- unique(c(aus_passthrough_ls[["extended"]], rev_ext_chr))
    }

    he_cfg <- make_he_pipeline_config_ls(
      extraction_scope_chr     = "full",
      macro_cache_path_chr     = cfg_ls[["macro_cache_path_1L_chr"]],
      stage1_ontology_ls       = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
      passthrough_meta_cols_ls = aus_passthrough_ls,
      ce_source_overrides_tb   = NULL,
      qa_overrides_tb          = cfg_ls[["qa_overrides_tb"]],
      study_meta_overrides_tb  = NULL
    )
    qa_html_1L <- file.path(cfg_ls[["output_dir_1L_chr"]], "qa_visual_compare.html")
    class_tb   <- ingested_ls[["aus_classifications_tb"]]
  } else {
    cfg_ls <- make_vc_pipeline_config_ls(
      batch_id_1L_chr           = "intl_471_2024aud",
      input_dir_1L_chr          = paths_ls[["input_dir_1L"]],
      output_dir_1L_chr         = paths_ls[["intl_out_dir_1L"]],
      file_names_chr            = c(summary = "intl_summary_in_memory", extended = "intl_extended_in_memory"),
      sheet_names_chr           = c(summary = NA_character_, extended = NA_character_),
      macro_cache_path_1L_chr   = paths_ls[["macro_cache_1L"]],
      qa_overrides_tb           = NULL,
      exclude_interventions_chr = eff_exclude_int_chr,
      exclude_qa_pattern_1L_chr = if (is.null(exclude_qa_pattern_1L_chr)) "IMPLAUSIBLE" else exclude_qa_pattern_1L_chr,
      exclude_conv_statuses_chr = if (is.null(exclude_conv_statuses_chr)) c("Implausible_Conversion", "Minor_Source_Diff") else exclude_conv_statuses_chr,
      allow_ce_only_lgl         = allow_ce_only_lgl
    )
    raw_ls <- update_intl_raw_ls(ingested_ls[["intl_summary_tb"]], ingested_ls[["intl_extended_tb"]])

    intl_sum_meta_chr <- c(
      "Quality", "Cost_Components",
      "CE_Code_Raw", "CE_Effective_Raw", "EAG_PF_Fallback_Chr",
      "Raw_Extended_Results_Text", ".summary_row_id"
    )
    if (include_reviewer_ce_1L_lgl && !is.null(raw_ls[["summary"]])) {
      intl_sum_meta_chr <- unique(c(
        intl_sum_meta_chr,
        intersect(target_rev_chr, names(raw_ls[["summary"]]))
      ))
    }

    he_cfg <- make_he_pipeline_config_ls(
      extraction_scope_chr      = "ce_only",
      adjust_unconverted_ce_lgl = FALSE,
      macro_cache_path_chr      = cfg_ls[["macro_cache_path_1L_chr"]],
      stage1_ontology_ls        = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
      passthrough_meta_cols_ls  = list(
        summary  = intl_sum_meta_chr,
        extended = character(0)
      )
    )
    qa_html_1L <- NULL
    class_tb   <- ingested_ls[["int_classifications_tb"]]
  }

  if (!is.null(grain_cols_chr)) {
    he_cfg[["grain_cols_chr"]] <- unique(grain_cols_chr)
  } else if (cohort_1L_chr == "International") {
    he_cfg[["grain_cols_chr"]] <- union(he_cfg[["grain_cols_chr"]], "Final_Result_Text")
  } else {
    he_cfg[["grain_cols_chr"]] <- setdiff(he_cfg[["grain_cols_chr"]], "Final_Result_Text")
  }

  pipe_ls <- make_he_pipeline_results_ls(
    raw_data_ls          = raw_ls,
    assemble_master_fn   = make_stage1_master_ls,
    config_ls            = he_cfg,
    stop_after_stage_chr = "stage5_export",
    html_out_path_chr    = qa_html_1L,
    open_browser_lgl     = FALSE
  )

  joined_tb <- pipe_ls %>%
    make_joined_catalogue_tb() %>%
    add_study_classifications(class_meta_tb = class_tb)

  if (cohort_1L_chr == "International" && "EAG_PF_Fallback_Chr" %in% names(joined_tb)) {
    joined_tb <- joined_tb %>%
      dplyr::mutate(
        Class_PF_Category = dplyr::if_else(
          is.na(.data[["Class_PF_Category"]]) &
            !is.na(.data[["EAG_PF_Fallback_Chr"]]) &
            !.data[["EAG_PF_Fallback_Chr"]] %in% c("", "Unsure", "Uncategorised"),
          .data[["EAG_PF_Fallback_Chr"]],
          .data[["Class_PF_Category"]]
        )
      )
  }
  if (isTRUE(exclude_neuromod_1L_lgl)) {
    neuromod_pat_1L_chr <- paste0(
      "(neuromodulation|\\bect\\b|electroconvulsive|\\brtms\\b|\\bitbs\\b|",
      "\\bdtms\\b|\\btdcs\\b|transcranial|deep brain|\\bdbs\\b|",
      "neurofeedback|vagus nerve|cranial electrostimulation|alpha-stim)"
    )
    spt_chr <- if ("Class_SPT_Code" %in% names(joined_tb)) {
      stringr::str_squish(dplyr::coalesce(as.character(joined_tb[["Class_SPT_Code"]]), ""))
    } else {
      rep("", nrow(joined_tb))
    }
    int_chr <- stringr::str_squish(dplyr::coalesce(as.character(joined_tb[["Final_Intervention"]]), ""))

    is_neuromod_lgl <- stringr::str_detect(int_chr, stringr::regex(neuromod_pat_1L_chr, ignore_case = TRUE)) |
      stringr::str_detect(spt_chr, stringr::regex(neuromod_pat_1L_chr, ignore_case = TRUE))

    if (cohort_1L_chr == "International" &&
        ".summary_row_id" %in% names(joined_tb) &&
        !is.null(ingested_ls[["intl_summary_tb"]]) &&
        "Intervention description code" %in% names(ingested_ls[["intl_summary_tb"]])) {
      intl_neuromod_ids <- ingested_ls[["intl_summary_tb"]] %>%
        dplyr::mutate(
          .summary_row_id = dplyr::row_number(),
          .id_code        = transform_to_normalized_inter_desc_code(.data[["Intervention description code"]])
        ) %>%
        dplyr::filter(dplyr::coalesce(.data[[".id_code"]], "") == "Neuromodulation") %>%
        dplyr::pull(".summary_row_id")
      is_neuromod_lgl <- is_neuromod_lgl | (joined_tb[[".summary_row_id"]] %in% intl_neuromod_ids)
    }

    joined_tb <- joined_tb[!is_neuromod_lgl, , drop = FALSE]
  }

  if (isTRUE(exclude_med_proc_1L_lgl)) {
    med_pat_1L_chr <- "(^pharmacotherapy$|\\bsertraline\\b|\\besketamine\\b|\\bketamine\\b)"
    joined_tb <- transform_to_harmonize_pf_taxonomy(joined_tb)

    spt_chr <- if ("Class_SPT_Code" %in% names(joined_tb)) {
      stringr::str_squish(dplyr::coalesce(as.character(joined_tb[["Class_SPT_Code"]]), ""))
    } else {
      rep("", nrow(joined_tb))
    }
    int_chr <- stringr::str_squish(dplyr::coalesce(as.character(joined_tb[["Final_Intervention"]]), ""))
    pf_chr  <- if ("Class_PF_Category" %in% names(joined_tb)) {
      stringr::str_squish(dplyr::coalesce(as.character(joined_tb[["Class_PF_Category"]]), ""))
    } else {
      rep("", nrow(joined_tb))
    }

    is_sole_med_lgl <- tolower(pf_chr) == "medications and procedures (out of scope)"
    is_med_arm_lgl  <- stringr::str_detect(int_chr, stringr::regex(med_pat_1L_chr, ignore_case = TRUE)) |
      stringr::str_detect(spt_chr, stringr::regex(med_pat_1L_chr, ignore_case = TRUE))

    joined_tb <- joined_tb[!(is_sole_med_lgl | is_med_arm_lgl), , drop = FALSE]

    if ("Class_PF_Category" %in% names(joined_tb)) {
      joined_tb[["Class_PF_Category"]] <- vapply(
        joined_tb[["Class_PF_Category"]],
        function(s) {
          if (is.na(s) || !nzchar(stringr::str_squish(s))) return(NA_character_)
          parts <- stringr::str_squish(strsplit(s, "|", fixed = TRUE)[[1L]])
          keep  <- parts[nzchar(parts) & tolower(parts) != "medications and procedures (out of scope)"]
          if (length(keep) == 0L) NA_character_ else paste(keep, collapse = " | ")
        },
        character(1L),
        USE.NAMES = FALSE
      )
    }
  }
  clean_tb <- joined_tb %>%
    update_to_clean_filtered_catalogue_tb(
      pipe_res_ls              = pipe_ls,
      config_ls                = cfg_ls,
      perspective_priority_chr = perspective_priority_chr
    ) %>%
    make_ce_ready_input_tb()

  if (cohort_1L_chr == "International") {
    clean_tb <- dplyr::mutate(clean_tb, Is_International = TRUE)
  }

  classified_tb <- add_ce_classifications(
    data_tb           = clean_tb,
    t_low_aud_1L_dbl  = cfg_ls[["t_low_aud_1L_dbl"]],
    t_high_aud_1L_dbl = cfg_ls[["t_high_aud_1L_dbl"]],
    wtp_aud_1L_dbl    = cfg_ls[["wtp_aud_1L_dbl"]],
    prob_cut_1L_dbl   = cfg_ls[["prob_cut_1L_dbl"]]
  )

  if (include_reviewer_ce_1L_lgl) {
    raw_rev_present_chr <- intersect(eff_reviewer_cols_chr, names(classified_tb))
    has_direct_rev_lgl  <- "CE_Code_Reviewer" %in% names(classified_tb) &&
      !("CE_Code_Reviewer" %in% eff_reviewer_cols_chr)

    if (length(raw_rev_present_chr) > 0L || has_direct_rev_lgl) {
      grp_cols_chr <- intersect(
        c("Paper_id", ".summary_row_id", "Perspective"),
        names(classified_tb)
      )
      has_item_nbr_col <- "CE_Item_Nbr" %in% names(classified_tb)
      has_src_ord_col  <- ".src_row_ord" %in% names(classified_tb)

      # Strictly parse "1", "12", "(1)", "(12)" -> integer; everything else -> NA_integer_
      parse_ce_item_int <- function(x) {
        txt <- stringr::str_squish(as.character(x))
        ok  <- !is.na(txt) & grepl("^(?:[1-9]\\d*|\\([1-9]\\d*\\))$", txt, perl = TRUE)
        out <- rep(NA_integer_, length(txt))
        if (any(ok)) {
          out[ok] <- suppressWarnings(as.integer(gsub("[()]", "", txt[ok])))
        }
        out
      }
      # Keep parsed CE_Item_Nbr in .src_row_ord order until the first backward step
      # (e.g., 5772: 1,2,3,4,5,1,2 -> 1,2,3,4,5,NA,NA so .fallback_idx takes over).
      # Non-decreasing Pattern B sequences (e.g., 5727: 1,1,2,2,3,3) are kept intact.
      mask_restarted_items <- function(item_int, src_ord) {
        n <- length(item_int)
        if (n == 0L) return(integer(0))
        o <- order(src_ord, na.last = TRUE)
        v <- item_int[o]
        prev_max  <- -Inf
        restarted <- FALSE
        for (i in seq_len(n)) {
          vi <- v[i]
          if (is.na(vi)) next
          if (restarted || vi < prev_max) {
            restarted <- TRUE
            v[i] <- NA_integer_
          } else {
            prev_max <- vi
          }
        }
        out <- integer(n)
        out[o] <- v
        out
      }

      if (length(grp_cols_chr) > 0L) {
        classified_tb <- classified_tb %>%
          dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols_chr))) %>%
          dplyr::mutate(
            .fallback_idx = if (has_src_ord_col) {
              dplyr::coalesce(
                as.integer(rank(.data[[".src_row_ord"]], ties.method = "first", na.last = "keep")),
                dplyr::row_number()
              )
            } else {
              dplyr::row_number()
            },
            .arm_item_idx = if (has_item_nbr_col) {
              .parsed_item <- parse_ce_item_int(.data[["CE_Item_Nbr"]])
              if (has_src_ord_col) {
                .parsed_item <- mask_restarted_items(.parsed_item, .data[[".src_row_ord"]])
              }
              dplyr::coalesce(.parsed_item, .data[[".fallback_idx"]])
            } else {
              .data[[".fallback_idx"]]
            }
          ) %>%
          dplyr::ungroup() %>%
          dplyr::select(-".fallback_idx")
      } else {
        classified_tb <- classified_tb %>%
          dplyr::mutate(
            .arm_item_idx = if (has_item_nbr_col) {
              dplyr::coalesce(
                parse_ce_item_int(.data[["CE_Item_Nbr"]]),
                dplyr::row_number()
              )
            } else {
              dplyr::row_number()
            }
          )
      }
      parsed_rev_ls <- lapply(raw_rev_present_chr, function(col_nm) {
        transform_reviewer_ce(classified_tb[[col_nm]], classified_tb[[".arm_item_idx"]])
      })
      if (has_direct_rev_lgl) {
        direct_chr <- as.character(classified_tb[["CE_Code_Reviewer"]])
        direct_chr[!is.na(direct_chr) & !nzchar(trimws(direct_chr))] <- NA_character_
        parsed_rev_ls <- c(list(direct_chr), parsed_rev_ls)
      }

      ce_code_rev_chr <- if (length(parsed_rev_ls) == 1L) {
        parsed_rev_ls[[1L]]
      } else {
        do.call(dplyr::coalesce, parsed_rev_ls)
      }

      classified_tb <- classified_tb %>%
        dplyr::mutate(
          CE_Classification_Algo       = .data[["CE_Classification"]],
          CE_Needs_Escalation_Algo_lgl = .data[["CE_Needs_Escalation_lgl"]],
          CE_Code_Reviewer             = ce_code_rev_chr,
          CE_Classification            = dplyr::coalesce(.data[["CE_Code_Reviewer"]], .data[["CE_Classification_Algo"]]),
          CE_Needs_Escalation_lgl      = .data[["CE_Classification"]] == "Uncertain",
          CE_Algo_Matches_Reviewer_lgl = .data[["CE_Classification"]] == .data[["CE_Classification_Algo"]]
        )
    }
  }
  ee_dropped_tb <- NULL
  if (!is.null(ee_exclusive_chr) && length(ee_exclusive_chr) > 0L) {
    ee_filter_ls <- make_ee_type_filter_ls(
      tb                      = classified_tb,
      ee_exclusive_chr        = ee_exclusive_chr,
      ee_priority_chr         = ee_priority_chr,
      treat_nb_as_cba_1L_lgl  = treat_nb_as_cba_1L_lgl,
      inherit_dom_cua_1L_chr  = inherit_dom_cua_1L_chr,
      dedup_within_cba_1L_lgl = dedup_within_cba_1L_lgl
    )
    classified_tb <- ee_filter_ls[["kept_tb"]]
    ee_dropped_tb <- ee_filter_ls[["dropped_tb"]]
  }
  summary_tb <- make_ce_summary_tb(classified_tb)
  html_1L    <- if (export_html_1L_lgl) {
    write_vc_pipeline_outputs(classified_tb = classified_tb, summary_tb = summary_tb, config_ls = cfg_ls)
  } else {
    NA_character_
  }

  qa_audit_ls <- if (cohort_1L_chr == "International") {
    make_intl_qa_audit_ls(ingested_ls[["intl_summary_tb"]], pipe_ls, clean_tb, classified_tb)
  } else {
    NULL
  }

  list(
    cfg_ls        = cfg_ls,
    pipe_ls       = pipe_ls,
    clean_tb      = clean_tb,
    classified_tb = classified_tb,
    summary_tb    = summary_tb,
    html_path_1L  = html_1L,
    qa_audit_ls   = qa_audit_ls,
    ee_dropped_tb = ee_dropped_tb
  )
}

#' Build Shared Cohort Comparison Base Table
#'
#' Aligns Pooled, Australian, and International cohort summary counts and optional extended percentages across shared grouping keys.
#'
#' @param aus_tb Tibble of Australian cohort summary counts grouped by `key_cols_chr`.
#' @param intl_tb Tibble of international cohort summary counts grouped by `key_cols_chr`.
#' @param pool_tb Tibble of pooled cohort summary counts grouped by `key_cols_chr`.
#' @param key_cols_chr Character vector of join key column names shared across cohort summary tables.
#' @param include_extended_pct_1L_lgl Logical scalar; whether to compute extended percentage breakdowns and conclusive-comparison counts.
#'
#' @return Tibble containing joined cohort counts and percentages keyed by `key_cols_chr`.
#' @keywords internal
make_cohort_comparison_base_tb <- function(
    aus_tb,
    intl_tb,
    pool_tb,
    key_cols_chr,
    include_extended_pct_1L_lgl = FALSE
) {
  prep_cohort_tb <- function(tb, prefix_1L) {
    out_tb <- tb %>%
      dplyr::transmute(
        dplyr::across(dplyr::all_of(key_cols_chr)),
        !!paste0(prefix_1L, "_Papers")      := .data[["Papers"]],
        !!paste0(prefix_1L, "_Comparisons") := .data[["Comparisons"]],
        !!paste0(prefix_1L, "_CE")          := .data[["Cost-effective"]],
        !!paste0(prefix_1L, "_Not_CE")      := .data[["Not cost-effective"]],
        !!paste0(prefix_1L, "_Uncertain")   := .data[["Uncertain cost-effectiveness"]],
        !!paste0(prefix_1L, "_Pct_CE")      := round(100 * .data[["Cost-effective"]] / pmax(.data[["Comparisons"]], 1L), 1)
      )
    if (isTRUE(include_extended_pct_1L_lgl)) {
      out_tb <- out_tb %>%
        dplyr::mutate(
          !!paste0(prefix_1L, "_Pct_Not_CE")    := round(100 * .data[[paste0(prefix_1L, "_Not_CE")]] / pmax(.data[[paste0(prefix_1L, "_Comparisons")]], 1L), 1),
          !!paste0(prefix_1L, "_Pct_Uncertain") := round(100 * .data[[paste0(prefix_1L, "_Uncertain")]] / pmax(.data[[paste0(prefix_1L, "_Comparisons")]], 1L), 1),
          !!paste0(prefix_1L, "_Conclusive_N")  := .data[[paste0(prefix_1L, "_CE")]] + .data[[paste0(prefix_1L, "_Not_CE")]],
          !!paste0(prefix_1L, "_Pct_CE_Concl")  := dplyr::if_else(
            (.data[[paste0(prefix_1L, "_CE")]] + .data[[paste0(prefix_1L, "_Not_CE")]]) > 0L,
            round(100 * .data[[paste0(prefix_1L, "_CE")]] / (.data[[paste0(prefix_1L, "_CE")]] + .data[[paste0(prefix_1L, "_Not_CE")]]), 1),
            NA_real_
          )
        )
    }
    out_tb
  }

  pool_sbs_tb <- prep_cohort_tb(pool_tb, "Pooled")
  aus_sbs_tb  <- prep_cohort_tb(aus_tb, "Aus")
  intl_sbs_tb <- prep_cohort_tb(intl_tb, "Intl")

  count_cols_chr <- grep(
    "_(Papers|Comparisons|CE|Not_CE|Uncertain|Conclusive_N)$",
    c(names(pool_sbs_tb), names(aus_sbs_tb), names(intl_sbs_tb)),
    value = TRUE
  )

  pool_sbs_tb %>%
    dplyr::left_join(aus_sbs_tb, by = key_cols_chr) %>%
    dplyr::left_join(intl_sbs_tb, by = key_cols_chr) %>%
    dplyr::mutate(
      dplyr::across(dplyr::all_of(unique(count_cols_chr)), ~ tidyr::replace_na(.x, 0L))
    )
}

#' Make the manuscript-summary audit bundle stored inside `report_ls[["manuscript_ls"]]`
#' @param cohort_ls Cohort input list containing `pipe_ls[["updated_inputs_ls"]][["summary"]]` when `manuscript_summary_tb` is `NULL`.
#' @param full_tb Full reference tibble produced by `make_full_reference_tb()`.
#' @param manuscript_summary_tb Optional explicit reviewer `summary` tibble.
#' @param manuscript_non_clinical_lbl_1L_chr Length-1 character label for non-clinical settings (e.g., `"Community"` or `"Non-clinical"`).
#' @param manuscript_interv_rename_chr Optional named character vector of intervention display renames.
#' @param manuscript_interv_order_chr Optional character vector giving display row order for interventions.
#' @param manuscript_include_grand_total_1L_lgl Length-1 logical indicating whether to append a grand-total row.
#' @param manuscript_snapshot_tb Optional frozen Word-table snapshot tibble (`Intervention`, `Delivery_Setting`, `MS_*` counts).
#' @param manuscript_snapshot_lbl_1L_chr Length-1 character label for the frozen snapshot comparison.
#' @param manuscript_reconcile_tiers_chr Character vector of pipeline tiers to reconcile (`"interv"`, `"primary"`, `"priority"`, `"all"`).
#' @param manuscript_triage_tb Optional snapshot annotation tibble joined on `summary_row_idx` and `Study_ID`.
#' @param manuscript_footnotes_chr Optional character vector of footnotes displayed beneath the manuscript mirror table.
#' @param manuscript_notes_cols_chr Optional character vector of explicit summary columns to scan for notes.
#' @return A named list with `has_manuscript_1L_lgl` and, when present, mirror, snapshot, reconciliation, and notes objects.
#' @export
make_cohort_manuscript_ls <- function(cohort_ls,
                                      report_ls,
                                      manuscript_summary_tb                 = NULL,
                                      manuscript_non_clinical_lbl_1L_chr    = "Non-clinical",
                                      manuscript_interv_rename_chr          = NULL,
                                      manuscript_interv_order_chr           = NULL,
                                      manuscript_include_grand_total_1L_lgl = TRUE,
                                      manuscript_snapshot_tb                = NULL,
                                      manuscript_snapshot_lbl_1L_chr        = "Reviewer Word manuscript table",
                                      manuscript_reconcile_tiers_chr        = c("interv", "primary"),
                                      manuscript_triage_tb                  = NULL,
                                      manuscript_footnotes_chr              = NULL,
                                      manuscript_notes_cols_chr             = NULL) {
  summary_tb <- if (!is.null(manuscript_summary_tb)) {
    manuscript_summary_tb
  } else if (is.list(cohort_ls)) {
    cohort_ls[["pipe_ls"]][["updated_inputs_ls"]][["summary"]]
  } else {
    NULL
  }

  if (is.null(summary_tb) || !is.data.frame(summary_tb) || nrow(summary_tb) == 0L) {
    return(list(has_manuscript_1L_lgl = FALSE))
  }

  manuscript_source_ls <- if (!is.null(manuscript_summary_tb)) {
    list(pipe_ls = list(updated_inputs_ls = list(summary = manuscript_summary_tb)))
  } else {
    cohort_ls
  }

  mirror_ls <- make_manuscript_mirror_ls(
    manuscript_source_ls,
    non_clinical_lbl_1L        = manuscript_non_clinical_lbl_1L_chr,
    interv_rename_chr          = manuscript_interv_rename_chr,
    interv_order_chr           = manuscript_interv_order_chr,
    include_grand_total_1L_lgl = manuscript_include_grand_total_1L_lgl
  )

  snapshot_ls <- if (!is.null(manuscript_snapshot_tb) && is.data.frame(manuscript_snapshot_tb) && nrow(manuscript_snapshot_tb) > 0L) {
    make_manuscript_snapshot_ls(mirror_ls, manuscript_snapshot_tb)
  } else {
    NULL
  }

  norm_tiers_chr <- unique(vapply(
    intersect(manuscript_reconcile_tiers_chr, c("interv", "primary", "comp", "priority", "all")),
    function(tr_1L) if (identical(tr_1L, "comp")) "primary" else tr_1L,
    character(1L)
  ))
  reconcile_ls        <- list()
  reconcile_tagged_ls <- list()
  for (report_tier_1L_chr in norm_tiers_chr) {
    reconcile_tier_1L_chr <- if (identical(report_tier_1L_chr, "primary")) "comp" else report_tier_1L_chr
    reconcile_obj_ls <- make_manuscript_reconciliation_ls(
      ms_mirror_ls = mirror_ls,
      report_ls    = report_ls,
      tier_1L_chr  = reconcile_tier_1L_chr
    )
    reconcile_ls[[report_tier_1L_chr]]        <- reconcile_obj_ls
    reconcile_tagged_ls[[report_tier_1L_chr]] <- add_manuscript_triage_tb(
      diff_tb   = reconcile_obj_ls[["diff_tb"]],
      triage_tb = if (identical(report_tier_1L_chr, "interv")) manuscript_triage_tb else NULL
    )
  }

  notes_ls <- make_manuscript_summary_notes_ls(summary_tb, note_cols_chr = manuscript_notes_cols_chr)

  n_manuscript_eval_1L_int <- if (is.data.frame(mirror_ls[["item_tb"]])) {
    as.integer(nrow(mirror_ls[["item_tb"]]))
  } else {
    0L
  }
  n_snapshot_diff_1L_int <- if (!is.null(snapshot_ls)) {
    as.integer(snapshot_ls[["n_diff_cells"]])
  } else {
    NA_integer_
  }
  n_interv_diff_1L_int <- if (!is.null(reconcile_ls[["interv"]]) && is.data.frame(reconcile_ls[["interv"]][["diff_tb"]])) {
    as.integer(nrow(reconcile_ls[["interv"]][["diff_tb"]]))
  } else {
    NA_integer_
  }
  n_primary_diff_1L_int <- if (!is.null(reconcile_ls[["primary"]]) && is.data.frame(reconcile_ls[["primary"]][["diff_tb"]])) {
    as.integer(nrow(reconcile_ls[["primary"]][["diff_tb"]]))
  } else {
    NA_integer_
  }
  n_excl_flag_1L_int <- as.integer(sum(notes_ls[["notes_tb"]][["Status"]] == "Exclusion / Scope"))
  n_open_flag_1L_int <- as.integer(sum(notes_ls[["notes_tb"]][["Status"]] == "Open Action / Double-Check"))

  list(
    has_manuscript_1L_lgl    = TRUE,
    non_clinical_lbl_1L_chr  = manuscript_non_clinical_lbl_1L_chr,
    snapshot_lbl_1L_chr      = manuscript_snapshot_lbl_1L_chr,
    footnotes_chr            = manuscript_footnotes_chr,
    mirror_ls                = mirror_ls,
    snapshot_ls              = snapshot_ls,
    reconcile_ls             = reconcile_ls,
    reconcile_tagged_ls      = reconcile_tagged_ls,
    notes_tb                 = notes_ls[["notes_tb"]],
    notes_summary_tb         = notes_ls[["notes_summary_tb"]],
    validity_summary_1L_chr  = notes_ls[["validity_summary_1L_chr"]],
    n_summary_rows_1L_int    = as.integer(nrow(summary_tb)),
    n_manuscript_eval_1L_int = n_manuscript_eval_1L_int,
    n_snapshot_diff_1L_int   = n_snapshot_diff_1L_int,
    n_interv_diff_1L_int     = n_interv_diff_1L_int,
    n_primary_diff_1L_int    = n_primary_diff_1L_int,
    n_excl_flag_1L_int       = n_excl_flag_1L_int,
    n_open_flag_1L_int       = n_open_flag_1L_int
  )
}

#' Make cohort selection applying perspective priority, grain filter, and conflict policy
#'
#' @param tb Cohort `classified_tb` tibble.
#' @param cohort_label_1L_chr Cohort label (`"Australia"` or `"International"`).
#' @param gt_high_not_ce_1L_lgl Logical upper-threshold rule passed to `add_official_ce_qa_tb()`.
#' @param persp_priority_chr Permutation of `c("Societal", "Healthcare", "Payer")`, or `NULL` when `grain_1L_chr == "all"`.
#' @param grain_1L_chr One of `"paper_interv"`, `"paper_comp"`, `"priority"`, or `"all"`.
#' @param conflict_policy_1L_chr Either `"keep"` or `"exclude_active"`.
#' @param conflict_timing_1L_chr Either `"after_collapse"` (default) or `"before_collapse"`.
#' @param algo_verdict_col_1L_chr Either `"CE_Algo_Fixed"` or `"CE_Classification_Algo"`.
#' @param marginal_ce_policy_1L_chr Either `"strict"` or `"compatible"`.
#' @param exclude_med_only_arm_1L_lgl Logical; exclude medication-only arms via `calculate_med_only_arm_lgl()`.
#' @return Named list with `selected_tb`, `audit_tb`, `dropped_tb`, and `counts_ls`.
#' @keywords internal
make_cohort_policy_selection_ls <- function(
    tb,
    cohort_label_1L_chr,
    gt_high_not_ce_1L_lgl,
    persp_priority_chr          = c("Societal", "Healthcare", "Payer"),
    grain_1L_chr                = c("paper_interv", "paper_comp", "priority", "all"),
    conflict_policy_1L_chr      = c("keep", "exclude_active"),
    conflict_timing_1L_chr      = c("after_collapse", "before_collapse"),
    algo_verdict_col_1L_chr     = c("CE_Algo_Fixed", "CE_Classification_Algo"),
    marginal_ce_policy_1L_chr   = c("strict", "compatible"),
    exclude_med_only_arm_1L_lgl = TRUE
) {
  grain_1L_chr              <- match.arg(grain_1L_chr)
  conflict_policy_1L_chr    <- match.arg(conflict_policy_1L_chr)
  conflict_timing_1L_chr    <- match.arg(conflict_timing_1L_chr)
  algo_verdict_col_1L_chr   <- match.arg(algo_verdict_col_1L_chr)
  marginal_ce_policy_1L_chr <- match.arg(marginal_ce_policy_1L_chr)

  if (!identical(grain_1L_chr, "all") && is.null(persp_priority_chr)) {
    stop(
      "`persp_priority_chr` must be a permutation of c('Societal', 'Healthcare', 'Payer') when `grain_1L_chr != 'all'`.",
      call. = FALSE
    )
  }

  # 1. Refresh QA + conflict columns (drop stale copies first)
  work_tb <- tb %>%
    dplyr::select(-dplyr::any_of(c(
      "CE_Algo_Fixed", "CE_Algo_Allowable", "CE_Why_Flagged", "CE_Review_Status",
      "Range_In_CI_lgl", "Prob_Missed_lgl",
      "CE_Classification_Reviewer", "CE_Algo_Verdict_Used",
      "CE_Algo_Allowable_Used", "Conflict_Type", "Active_Conflict_lgl",
      "In_Interv_1perInt_lgl", "Interv_View_Lbl"
    ))) %>%
    add_official_ce_qa_tb(gt_high_not_ce_1L_lgl = gt_high_not_ce_1L_lgl) %>%
    add_ce_conflict_flags_tb(
      algo_verdict_col_1L_chr   = algo_verdict_col_1L_chr,
      marginal_ce_policy_1L_chr = marginal_ce_policy_1L_chr
    ) %>%
    dplyr::mutate(Cohort = cohort_label_1L_chr)

  n_input    <- nrow(work_tb)
  dropped_tb <- work_tb[0L, , drop = FALSE]

  # 2a. Optional conflict drop BEFORE perspective/grain collapse
  if (identical(conflict_policy_1L_chr, "exclude_active") &&
      identical(conflict_timing_1L_chr, "before_collapse")) {
    dropped_tb <- dplyr::filter(work_tb, dplyr::coalesce(.data[["Active_Conflict_lgl"]], FALSE))
    work_tb    <- dplyr::filter(work_tb, !dplyr::coalesce(.data[["Active_Conflict_lgl"]], FALSE))
  }

  # 3. Recompute perspective/grain flags fresh using requested persp_priority_chr
  excl_fn      <- if (isTRUE(exclude_med_only_arm_1L_lgl)) calculate_med_only_arm_lgl else NULL
  eff_prio_chr <- if (is.null(persp_priority_chr)) c("Societal", "Healthcare", "Payer") else persp_priority_chr

  if (!identical(grain_1L_chr, "all") || isTRUE(exclude_med_only_arm_1L_lgl)) {
    work_tb <- add_record_tier_flags_tb(
      work_tb,
      persp_priority_chr = eff_prio_chr,
      exclude_arm_fn     = excl_fn
    )
  }

  if (identical(grain_1L_chr, "paper_interv")) {
    stopifnot("In_Interv_1perInt_lgl" %in% names(work_tb))
    work_tb <- dplyr::filter(work_tb, dplyr::coalesce(as.logical(.data[["In_Interv_1perInt_lgl"]]), FALSE))
  } else if (identical(grain_1L_chr, "paper_comp")) {
    comp_flag_chr <- grep("Comp.*_lgl$", names(work_tb), value = TRUE)
    if (length(comp_flag_chr) == 0L) {
      stop("Could not detect 1/Comp flag column from `add_record_tier_flags_tb()`. Inspect `grep('_lgl$', names(work_tb), value = TRUE)`.", call. = FALSE)
    }
    work_tb <- dplyr::filter(work_tb, dplyr::coalesce(as.logical(.data[[comp_flag_chr[1L]]]), FALSE))
  } else if (identical(grain_1L_chr, "priority")) {
    prio_flag_chr <- grep("Prio.*_lgl$", names(work_tb), value = TRUE)
    if (length(prio_flag_chr) == 0L) {
      stop("Could not detect Priority flag column from `add_record_tier_flags_tb()`. Inspect `grep('_lgl$', names(work_tb), value = TRUE)`.", call. = FALSE)
    }
    work_tb <- dplyr::filter(work_tb, dplyr::coalesce(as.logical(.data[[prio_flag_chr[1L]]]), FALSE))
  }

  n_post_grain <- nrow(work_tb)
  audit_tb     <- work_tb

  # 2b. Default conflict drop AFTER perspective/grain collapse
  if (identical(conflict_policy_1L_chr, "exclude_active") &&
      identical(conflict_timing_1L_chr, "after_collapse")) {
    dropped_tb <- dplyr::filter(work_tb, dplyr::coalesce(.data[["Active_Conflict_lgl"]], FALSE))
    work_tb    <- dplyr::filter(work_tb, !dplyr::coalesce(.data[["Active_Conflict_lgl"]], FALSE))
  }

  list(
    selected_tb = work_tb,
    audit_tb    = audit_tb,
    dropped_tb  = dropped_tb,
    counts_ls   = list(
      cohort       = cohort_label_1L_chr,
      n_input      = n_input,
      n_post_grain = n_post_grain,
      n_dropped    = nrow(dropped_tb),
      n_final      = nrow(work_tb),
      n_final_hq   = sum(get_high_quality_lgl(work_tb[["Quality"]]), na.rm = TRUE)
    )
  )
}


#' Make a cohort validation report bundle
#' @description Builds the structured list of tables, confusion matrices, audit flags,
#'   tooltips, and optional Tab 9 manuscript-summary audit outputs consumed by
#'   [make_reviewer_rmd_chr()] and [knit_cohort_review_html()].
#' @param cohort_label_1L_chr Length-1 character display title for the cohort
#'   (e.g., `"Australia"` or `"International"`).
#' @param cohort_ls Locked cohort results list containing `classified_tb` (and optional
#'   `pipe_ls` with `updated_inputs_ls[["summary"]]`), or a bare `classified_tb` tibble.
#' @param cohort_tag_1L_chr Length-1 character short tag used as a prefix for CSV/Excel
#'   export filenames (defaults to the first 4 upper-case letters of `cohort_label_1L_chr`).
#' @param manual_notes_tb Optional tibble of project-specific review notes to display on Tab 2.
#' @param prio_subset_ls Optional priority-perspective subset object (list containing
#'   `classified_tb`, or a bare tibble).
#' @param prio_subset_lbl_1L_chr Optional length-1 character column/subset label for
#'   `prio_subset_ls` (defaults to `"Priority Persp. Subset"` when supplied without a label).
#' @param prev_obj Optional prior baseline object used to compute Tab 6 change history.
#' @param extra_changes_tb Optional tibble of manual change-history rows appended on Tab 6.
#' @param default_tier_1L_chr Length-1 character name of the opening record-set tier;
#'   one of `"interv"` (default), `"primary"`, `"priority"`, or `"all"`.
#' @param persp_priority_chr Character vector specifying perspective tie-break priority
#'   (default `c("Societal", "Healthcare", "Payer")`).
#' @param exclude_arm_fn Predicate function identifying out-of-scope arms to exclude from
#'   primary tiers (default `calculate_med_only_arm_lgl`; pass `NULL` to disable).
#' @param exclude_reason_1L_chr Length-1 character audit reason displayed on Tab 5B for
#'   excluded rows.
#' @param exclude_issue_type_1L_chr Length-1 character issue type displayed on Tab 2 for
#'   excluded rows.
#' @param exclude_lbl_1L_chr Length-1 character short noun phrase used in overview prose
#'   and tooltips for excluded arms.
#' @param gt_high_not_ce_1L_lgl Length-1 logical; if `TRUE`, point estimates above
#'   `t_high_1L` are scored `"Not CE"` regardless of CI or probability evidence
#'   (default `FALSE`).
#' @param t_low_1L Length-1 numeric lower willingness-to-pay threshold (default `64000`).
#' @param t_high_1L Length-1 numeric upper willingness-to-pay threshold (default `96000`).
#' @param prob_cut_1L Length-1 numeric minimum cost-effectiveness probability cut-off
#'   (default `0.60`).
#' @param currency_sym_1L_chr Length-1 character currency display symbol
#'   (default `paste0("A", intToUtf8(36L))`).
#' @param target_curr_1L_chr Length-1 character target currency code (default `"AUD"`).
#' @param target_yr_1L_chr Length-1 character target price year (default `"2024"`).
#' @param roi_judgement_lbl_1L_chr Length-1 character verdict label assigned to ROI/BCR
#'   estimates greater than 1 without CI or probability evidence
#'   (default `"ROI > 1 (Judgement call)"`).
#' @param verdict_short_map_chr Optional named character vector mapping lowercase verdict
#'   patterns to short display labels.
#' @param raw_sum_col_1L_chr Length-1 character name of the raw summary extract column in
#'   `visual_compare_tb` (default `"Raw_Sum_CE_2024"`).
#' @param flag_citation_diffs_1L_lgl Length-1 logical; if `TRUE` (default), automatically
#'   flags mismatches between metadata and source citations on Tab 2.
#' @param extra_tips_ls Optional named list of header tooltip overrides or additions.
#' @param manuscript_summary_tb Optional explicit reviewer `summary` tibble for Tab 9.
#'   When `NULL`, auto-detected from `cohort_ls[["pipe_ls"]][["updated_inputs_ls"]][["summary"]]`.
#' @param manuscript_non_clinical_lbl_1L_chr Length-1 character display label for
#'   non-clinical settings on Tab 9 (e.g., `"Community"` or `"Non-clinical"`).
#' @param manuscript_interv_rename_chr Optional named character vector renaming intervention
#'   labels in the Tab 9 manuscript mirror table.
#' @param manuscript_interv_order_chr Optional character vector specifying display row order
#'   for interventions on Tab 9.
#' @param manuscript_include_grand_total_1L_lgl Length-1 logical; if `TRUE` (default),
#'   appends a grand-total row to the mirrored manuscript table.
#' @param manuscript_snapshot_tb Optional frozen reviewer Word-table snapshot tibble for
#'   Tab 9B version-drift checks (`Intervention`, `Delivery_Setting`, `MS_*` columns).
#' @param manuscript_snapshot_lbl_1L_chr Length-1 character display label describing
#'   `manuscript_snapshot_tb` on Tab 9B.
#' @param manuscript_reconcile_tiers_chr Character vector of pipeline tiers to reconcile
#'   against the summary mirror on Tab 9C (subset of `c("interv", "primary", "priority", "all")`;
#'   `"comp"` is accepted as an alias for `"primary"`).
#' @param manuscript_triage_tb Optional snapshot triage annotation tibble joined onto the
#'   Tab 9C `1 per Intervention` diff ledger; requires both `summary_row_idx` and `Study_ID`.
#' @param manuscript_footnotes_chr Optional character vector of footnotes displayed beneath
#'   the Tab 9A manuscript mirror table.
#' @param manuscript_notes_cols_chr Optional character vector of explicit `summary` column
#'   names to scan on Tab 9D (auto-detected when `NULL`).
#' @return A named list containing cohort metadata and counts (`cohort_1L`, `cohort_tag_1L`,
#'   `default_tier_1L`, `persp_priority_chr`, `persp_order_lbl_1L`, `has_excl_fn_lgl`,
#'   `exclude_reason_1L`, `exclude_lbl_1L`, `gt_high_not_ce_1L_lgl`, `t_low_1L`, `t_high_1L`,
#'   `prob_cut_1L`, `currency_sym_1L`, `target_curr_1L`, `target_yr_1L`, `target_lbl_1L`,
#'   `prio_subset_lbl_1L`, `n_studies`, `n_interv`, `n_primary`, `n_priority`, `n_all`,
#'   `n_med_excl`, `n_med_studies`, `tier_counts_ls`), summary/audit tables (`scope_tb`,
#'   `issues_tb`, `conv_ls`, `ce_tb`, `overlap_tb`, `interv_dropped_tb`, `changes_tb`,
#'   `glossary_tb`, `full_tb`, `tips_ls`), confusion-matrix objects (`cm_panels_meta`,
#'   `cm_interv_ls`, `cm_primary_ls`, `cm_priority_ls`, `cm_all_ls`, and their
#'   `cm_*_heading_1L` titles), and `manuscript_ls` (returned by [make_cohort_manuscript_ls()]).
#' @export
make_cohort_report_ls <- function(cohort_label_1L_chr,
                                  cohort_ls,
                                  cohort_tag_1L_chr                     = toupper(substr(cohort_label_1L_chr, 1L, 4L)),
                                  manual_notes_tb                       = NULL,
                                  prio_subset_ls                        = NULL,
                                  prio_subset_lbl_1L_chr                = NULL,
                                  prev_obj                              = NULL,
                                  extra_changes_tb                      = NULL,
                                  default_tier_1L_chr                   = "interv",
                                  persp_priority_chr                    = c("Societal", "Healthcare", "Payer"),
                                  exclude_arm_fn                        = calculate_med_only_arm_lgl,
                                  exclude_reason_1L_chr                 = "Excluded: medication-only intervention (out of scope)",
                                  exclude_issue_type_1L_chr             = "Medication-only intervention (excluded)",
                                  exclude_lbl_1L_chr                    = "medication-only interventions",
                                  gt_high_not_ce_1L_lgl                 = FALSE,
                                  t_low_1L                              = 64000,
                                  t_high_1L                             = 96000,
                                  prob_cut_1L                           = 0.60,
                                  currency_sym_1L_chr                   = paste0("A", intToUtf8(36L)),
                                  target_curr_1L_chr                    = "AUD",
                                  target_yr_1L_chr                      = "2024",
                                  roi_judgement_lbl_1L_chr              = "ROI > 1 (Judgement call)",
                                  verdict_short_map_chr                 = c(
                                    "read paper and make judgement call" = "ROI > 1 (Judgement call)"
                                  ),
                                  raw_sum_col_1L_chr                    = "Raw_Sum_CE_2024",
                                  flag_citation_diffs_1L_lgl            = TRUE,
                                  extra_tips_ls                         = NULL,
                                  manuscript_summary_tb                 = NULL,
                                  manuscript_non_clinical_lbl_1L_chr    = "Non-clinical",
                                  manuscript_interv_rename_chr          = NULL,
                                  manuscript_interv_order_chr           = NULL,
                                  manuscript_include_grand_total_1L_lgl = TRUE,
                                  manuscript_snapshot_tb                = NULL,
                                  manuscript_snapshot_lbl_1L_chr        = "Reviewer Word manuscript table",
                                  manuscript_reconcile_tiers_chr        = c("interv", "primary"),
                                  manuscript_triage_tb                  = NULL,
                                  manuscript_footnotes_chr              = NULL,
                                  manuscript_notes_cols_chr             = NULL) {
  default_tier_1L_chr <- match.arg(default_tier_1L_chr, c("interv", "primary", "priority", "all"))
  persp_order_lbl_1L  <- paste(persp_priority_chr, collapse = " > ")
  has_excl_fn_lgl     <- is.function(exclude_arm_fn)

  cl_tb <- if (is.data.frame(cohort_ls)) {
    cohort_ls
  } else if (is.list(cohort_ls)) {
    cohort_ls[["classified_tb"]]
  } else {
    NULL
  }
  if (is.null(cl_tb) || !is.data.frame(cl_tb) || nrow(cl_tb) == 0L) {
    stop("`cohort_ls` must be a non-empty `classified_tb` data frame or a list containing one.", call. = FALSE)
  }

  prio_tb <- if (is.null(prio_subset_ls)) {
    NULL
  } else if (is.data.frame(prio_subset_ls)) {
    prio_subset_ls
  } else if (is.list(prio_subset_ls)) {
    prio_subset_ls[["classified_tb"]]
  } else {
    NULL
  }
  eff_prio_lbl <- if (!is.null(prio_tb) && is.data.frame(prio_tb) && nrow(prio_tb) > 0L) {
    if (!is.null(prio_subset_lbl_1L_chr) && nzchar(trimws(prio_subset_lbl_1L_chr))) {
      trimws(prio_subset_lbl_1L_chr)
    } else {
      "Priority Persp. Subset"
    }
  } else {
    NULL
  }

  src_ctx_tb     <- get_source_context_tb(cohort_ls, raw_sum_col_1L_chr = raw_sum_col_1L_chr)
  author_year_tb <- get_study_author_year_tb(cl_tb, src_ctx_tb)
  conv_ls        <- make_currency_conv_ls(
    cohort_ls          = cohort_ls,
    author_year_tb     = author_year_tb,
    target_curr_1L_chr = target_curr_1L_chr,
    target_yr_1L_chr   = target_yr_1L_chr
  )

  tiered_tb <- add_record_tier_flags_tb(
    tb                    = cl_tb,
    persp_priority_chr    = persp_priority_chr,
    exclude_arm_fn        = exclude_arm_fn,
    exclude_reason_1L_chr = exclude_reason_1L_chr
  )

  base_tb <- transform_reviewer_base_tb(
    tagged_tb                = tiered_tb,
    src_ctx_tb               = src_ctx_tb,
    author_year_tb           = author_year_tb,
    conv_ls                  = conv_ls,
    gt_high_not_ce_1L_lgl    = gt_high_not_ce_1L_lgl,
    t_low_1L                 = t_low_1L,
    t_high_1L                = t_high_1L,
    prob_cut_1L              = prob_cut_1L,
    currency_sym_1L_chr      = currency_sym_1L_chr,
    roi_judgement_lbl_1L_chr = roi_judgement_lbl_1L_chr,
    verdict_short_map_chr    = verdict_short_map_chr,
    persp_priority_chr       = persp_priority_chr,
    exclude_arm_fn           = exclude_arm_fn,
    exclude_reason_1L_chr    = exclude_reason_1L_chr,
    prio_tb                  = prio_tb
  )

  tb_interv   <- dplyr::filter(base_tb, .data[["In_Interv_1perInt_lgl"]])
  tb_primary  <- dplyr::filter(base_tb, .data[["In_Primary_1perComp_lgl"]])
  tb_priority <- dplyr::filter(base_tb, .data[["In_Priority_Set_lgl"]])

  def_sfx <- function(tier_1L) if (identical(default_tier_1L_chr, tier_1L)) " (Default)" else ""
  excl_tag <- if (has_excl_fn_lgl) " (excludes out-of-scope)" else ""

  scope_rows_ls <- list(
    calculate_scope_row_tb(tb_interv,   paste0("1 per Intervention", excl_tag, def_sfx("interv"))),
    calculate_scope_row_tb(tb_primary,  paste0("1 per Comparison", def_sfx("primary"))),
    calculate_scope_row_tb(tb_priority, paste0("Priority: ICER over INMB/CBA", def_sfx("priority"))),
    calculate_scope_row_tb(base_tb,     paste0("All Records", if (has_excl_fn_lgl) " (incl. excluded & secondary)" else "", def_sfx("all")))
  )
  if (!is.null(eff_prio_lbl)) {
    tb_psub <- dplyr::filter(base_tb, dplyr::coalesce(.data[["In_Prio_Subset_Lbl"]] == "Yes", FALSE))
    scope_rows_ls[[length(scope_rows_ls) + 1L]] <- calculate_scope_row_tb(tb_psub, paste0("Subset: ", eff_prio_lbl))
  }
  scope_tb <- dplyr::bind_rows(scope_rows_ls)

  cm_interv_ls   <- calculate_confusion_mat_ls(tb_interv)
  cm_primary_ls  <- calculate_confusion_mat_ls(tb_primary)
  cm_priority_ls <- calculate_confusion_mat_ls(tb_priority)
  cm_all_ls      <- calculate_confusion_mat_ls(base_tb)

  cm_panels_meta <- list(
    list(id = "cm_interv",   label = sprintf("1 per Intervention (%d)", nrow(tb_interv)),             active = identical(default_tier_1L_chr, "interv")),
    list(id = "cm_primary",  label = sprintf("1 per Comparison (%d)", nrow(tb_primary)),              active = identical(default_tier_1L_chr, "primary")),
    list(id = "cm_priority", label = sprintf("Priority: ICER over INMB/CBA (%d)", nrow(tb_priority)), active = identical(default_tier_1L_chr, "priority")),
    list(id = "cm_all",      label = sprintf("All Records (%d)", nrow(base_tb)),                      active = identical(default_tier_1L_chr, "all"))
  )

  issues_tb <- make_data_input_issues_tb(
    base_tb                    = base_tb,
    conv_ls                    = conv_ls,
    author_year_tb             = author_year_tb,
    manual_notes_tb            = manual_notes_tb,
    flag_citation_diffs_1L_lgl = flag_citation_diffs_1L_lgl,
    exclude_issue_type_1L_chr  = exclude_issue_type_1L_chr
  )

  ce_tb <- make_ce_check_tb(base_tb, prio_subset_lbl_1L_chr = eff_prio_lbl)
  overlap_tb <- make_overlap_review_tb(base_tb, prio_subset_lbl_1L_chr = eff_prio_lbl)
  interv_dropped_tb <- make_interv_dropped_tb(
    base_tb                = base_tb,
    prio_subset_lbl_1L_chr = eff_prio_lbl,
    exclude_reason_1L_chr  = exclude_reason_1L_chr
  )
  changes_tb <- make_change_history_tb(
    curr_tb                  = cl_tb,
    author_year_tb           = author_year_tb,
    prev_obj                 = prev_obj,
    extra_changes_tb         = extra_changes_tb,
    gt_high_not_ce_1L_lgl    = gt_high_not_ce_1L_lgl,
    t_low_1L                 = t_low_1L,
    t_high_1L                = t_high_1L,
    prob_cut_1L              = prob_cut_1L,
    currency_sym_1L_chr      = currency_sym_1L_chr,
    roi_judgement_lbl_1L_chr = roi_judgement_lbl_1L_chr,
    verdict_short_map_chr    = verdict_short_map_chr
  )
  full_tb <- make_full_reference_tb(base_tb, prio_subset_lbl_1L_chr = eff_prio_lbl)

  summary_check_tb <- if (!is.null(manuscript_summary_tb)) {
    manuscript_summary_tb
  } else if (is.list(cohort_ls)) {
    cohort_ls[["pipe_ls"]][["updated_inputs_ls"]][["summary"]]
  } else {
    NULL
  }
  has_manuscript_input_1L_lgl <- is.data.frame(summary_check_tb) && nrow(summary_check_tb) > 0L

  manuscript_default_tips_ls <- if (has_manuscript_input_1L_lgl) {
    list(
      "MS_n"          = "Evaluation count in the reviewer summary sheet (or frozen Word manuscript snapshot).",
      "Tier_n"        = "Evaluation count in the automated pipeline tier (e.g., 1 per Intervention or 1 per Comparison).",
      "Diff_n"        = "Difference in evaluation count: pipeline tier minus summary mirror (negative = fewer in pipeline).",
      "Triage_Bucket" = "Optional snapshot annotation explaining the diff cause; unmatched rows show 'Unreviewed / new diff'.",
      "Owner"         = "Suggested follow-up owner for the reconciliation item (upstream library vs. summary sheet review)."
    )
  } else {
    NULL
  }
  eff_extra_tips_ls <- if (!is.null(manuscript_default_tips_ls)) {
    c(
      manuscript_default_tips_ls[setdiff(names(manuscript_default_tips_ls), names(extra_tips_ls))],
      extra_tips_ls
    )
  } else {
    extra_tips_ls
  }

  tips_ls <- make_header_tips_ls(
    t_low_1L               = t_low_1L,
    t_high_1L              = t_high_1L,
    prob_cut_1L            = prob_cut_1L,
    currency_sym_1L_chr    = currency_sym_1L_chr,
    target_lbl_1L_chr      = conv_ls[["target_lbl_1L"]],
    persp_order_lbl_1L_chr = persp_order_lbl_1L,
    default_tier_1L_chr    = default_tier_1L_chr,
    gt_high_not_ce_1L_lgl  = gt_high_not_ce_1L_lgl,
    prio_subset_lbl_1L_chr = eff_prio_lbl,
    exclude_lbl_1L_chr     = exclude_lbl_1L_chr,
    extra_tips_ls          = eff_extra_tips_ls
  )

  glossary_tb <- dplyr::tibble(
    `Column Header` = names(tips_ls),
    `Definition`    = unname(vapply(tips_ls, as.character, character(1L)))
  )

  n_med_excl    <- as.integer(sum(base_tb[["Is_Excluded_Interv_lgl"]], na.rm = TRUE))
  n_med_studies <- as.integer(dplyr::n_distinct(base_tb[["Study_ID"]][dplyr::coalesce(base_tb[["Is_Excluded_Interv_lgl"]], FALSE)]))

  report_ls <- list(
    cohort_1L              = cohort_label_1L_chr,
    cohort_tag_1L          = cohort_tag_1L_chr,
    default_tier_1L        = default_tier_1L_chr,
    persp_priority_chr     = persp_priority_chr,
    persp_order_lbl_1L     = persp_order_lbl_1L,
    has_excl_fn_lgl        = has_excl_fn_lgl,
    exclude_reason_1L      = exclude_reason_1L_chr,
    exclude_lbl_1L         = exclude_lbl_1L_chr,
    gt_high_not_ce_1L_lgl  = gt_high_not_ce_1L_lgl,
    t_low_1L               = t_low_1L,
    t_high_1L              = t_high_1L,
    prob_cut_1L            = prob_cut_1L,
    currency_sym_1L        = currency_sym_1L_chr,
    target_curr_1L         = target_curr_1L_chr,
    target_yr_1L           = target_yr_1L_chr,
    target_lbl_1L          = conv_ls[["target_lbl_1L"]],
    prio_subset_lbl_1L     = eff_prio_lbl,
    n_studies              = as.integer(dplyr::n_distinct(base_tb[["Study_ID"]])),
    n_interv               = as.integer(nrow(tb_interv)),
    n_primary              = as.integer(nrow(tb_primary)),
    n_priority             = as.integer(nrow(tb_priority)),
    n_all                  = as.integer(nrow(base_tb)),
    n_med_excl             = n_med_excl,
    n_med_studies          = n_med_studies,
    tier_counts_ls         = list(
      interv   = as.integer(nrow(tb_interv)),
      primary  = as.integer(nrow(tb_primary)),
      priority = as.integer(nrow(tb_priority)),
      all      = as.integer(nrow(base_tb))
    ),
    scope_tb               = scope_tb,
    cm_panels_meta         = cm_panels_meta,
    cm_interv_ls           = cm_interv_ls,
    cm_primary_ls          = cm_primary_ls,
    cm_priority_ls         = cm_priority_ls,
    cm_all_ls              = cm_all_ls,
    cm_interv_heading_1L   = sprintf("1 per Intervention%s — Reviewer Verdict vs. Auto Verdict (%d records%s)", def_sfx("interv"), nrow(tb_interv), if (has_excl_fn_lgl) "; excludes out-of-scope" else ""),
    cm_primary_heading_1L  = sprintf("1 per Comparison%s — Reviewer Verdict vs. Auto Verdict (%d records)", def_sfx("primary"), nrow(tb_primary)),
    cm_priority_heading_1L = sprintf("Priority: ICER over INMB/CBA%s — Reviewer Verdict vs. Auto Verdict (%d records)", def_sfx("priority"), nrow(tb_priority)),
    cm_all_heading_1L      = sprintf("All Records%s — Reviewer Verdict vs. Auto Verdict (%d records)", def_sfx("all"), nrow(base_tb)),
    issues_tb              = issues_tb,
    conv_ls                = conv_ls,
    ce_tb                  = ce_tb,
    overlap_tb             = overlap_tb,
    interv_dropped_tb      = interv_dropped_tb,
    changes_tb             = changes_tb,
    glossary_tb            = glossary_tb,
    full_tb                = full_tb,
    tips_ls                = tips_ls
  )

  report_ls[["manuscript_ls"]] <- make_cohort_manuscript_ls(
    cohort_ls                             = cohort_ls,
    report_ls                             = report_ls,
    manuscript_summary_tb                 = manuscript_summary_tb,
    manuscript_non_clinical_lbl_1L_chr    = manuscript_non_clinical_lbl_1L_chr,
    manuscript_interv_rename_chr          = manuscript_interv_rename_chr,
    manuscript_interv_order_chr           = manuscript_interv_order_chr,
    manuscript_include_grand_total_1L_lgl = manuscript_include_grand_total_1L_lgl,
    manuscript_snapshot_tb                = manuscript_snapshot_tb,
    manuscript_snapshot_lbl_1L_chr        = manuscript_snapshot_lbl_1L_chr,
    manuscript_reconcile_tiers_chr        = manuscript_reconcile_tiers_chr,
    manuscript_triage_tb                  = manuscript_triage_tb,
    manuscript_footnotes_chr              = manuscript_footnotes_chr,
    manuscript_notes_cols_chr             = manuscript_notes_cols_chr
  )

  report_ls
}

#' Make Reviewer Verdict vs. Auto Verdict confusion-matrix heatmap HTML
#' @param cm_ls Output list from `calculate_confusion_mat_ls()`.
#' @param heading_1L_chr Heading displayed above the matrix.
#' @param panel_id_1L_chr DOM id for toggle visibility.
#' @param hidden_1L_lgl Logical; when `TRUE`, starts hidden until activated by `make_cm_switcher_html()`.
#' @return `htmltools::tags$div` confusion-matrix card.
#' @export
make_confusion_heatmap_html <- function(cm_ls,
                                        heading_1L_chr,
                                        panel_id_1L_chr = "cm_panel",
                                        hidden_1L_lgl   = FALSE) {
  wrap_cls <- if (isTRUE(hidden_1L_lgl)) "vr-cm-wrap vr-cm-panel vr-cm-hidden" else "vr-cm-wrap vr-cm-panel"
  mat <- cm_ls[["mat"]]
  if (is.null(mat) || nrow(mat) == 0L || ncol(mat) == 0L) {
    return(htmltools::tags[["div"]](
      id = panel_id_1L_chr,
      class = wrap_cls,
      htmltools::tags[["div"]](class = "vr-cm-title", heading_1L_chr),
      htmltools::tags[["div"]](class = "vr-empty-note", "No scored records available for this tier.")
    ))
  }

  n_tot  <- cm_ls[["n_total"]]
  n_diag <- cm_ls[["n_diag"]]
  pct_d  <- if (n_tot > 0L) round(100 * n_diag / n_tot, 1L) else 0
  row_lv <- cm_ls[["row_lvls"]]
  col_lv <- cm_ls[["col_lvls"]]
  max_c  <- max(1L, max(mat))

  head_cells <- c(
    list(htmltools::tags[["th"]](class = "vr-cm-rowhead", "Reviewer \\ Auto")),
    lapply(col_lv, function(cl) htmltools::tags[["th"]](cl)),
    list(htmltools::tags[["th"]]("Row Total"))
  )

  body_rows <- lapply(seq_along(row_lv), function(i) {
    rl <- row_lv[i]
    rsum <- sum(mat[i, ])
    cells <- lapply(seq_along(col_lv), function(j) {
      cl <- col_lv[j]
      cnt <- as.integer(mat[i, j])
      is_diag <- identical(rl, cl)
      intensity <- if (cnt > 0L) 0.12 + 0.58 * sqrt(cnt / max_c) else 0
      bg_css <- if (cnt == 0L) {
        "#ffffff"
      } else if (is_diag) {
        sprintf("rgba(31, 138, 77, %.2f)", intensity)
      } else {
        sprintf("rgba(212, 130, 0, %.2f)", intensity)
      }
      fg_css <- if (intensity > 0.50) "#102016" else "#1c2836"
      pct_txt <- if (rsum > 0L && cnt > 0L) paste0(round(100 * cnt / rsum, 0L), "%") else ""
      htmltools::tags[["td"]](
        style = sprintf("background:%s;color:%s;%s", bg_css, fg_css, if (is_diag && cnt > 0L) "font-weight:700;" else ""),
        as.character(cnt),
        if (nzchar(pct_txt)) htmltools::tags[["span"]](class = "vr-cm-pct", pct_txt) else NULL
      )
    })
    htmltools::tags[["tr"]](
      c(
        list(htmltools::tags[["th"]](class = "vr-cm-rowhead", rl)),
        cells,
        list(htmltools::tags[["td"]](class = "vr-cm-total", as.character(rsum)))
      )
    )
  })

  col_totals <- colSums(mat)
  tot_row <- htmltools::tags[["tr"]](
    c(
      list(htmltools::tags[["th"]](class = "vr-cm-rowhead", "Column Total")),
      lapply(as.integer(col_totals), function(ct) htmltools::tags[["td"]](class = "vr-cm-total", as.character(ct))),
      list(htmltools::tags[["td"]](class = "vr-cm-total", as.character(n_tot)))
    )
  )

  htmltools::tags[["div"]](
    id = panel_id_1L_chr,
    class = wrap_cls,
    htmltools::tags[["div"]](class = "vr-cm-title", heading_1L_chr),
    htmltools::tags[["div"]](
      class = "vr-cm-meta",
      sprintf("Diagonal exact match: %d / %d (%.1f%%). Green = exact agreement; amber = mismatch / judgement / missing-CI review.", n_diag, n_tot, pct_d)
    ),
    htmltools::tags[["table"]](
      class = "vr-cm-table",
      htmltools::tags[["thead"]](htmltools::tags[["tr"]](head_cells)),
      htmltools::tags[["tbody"]](c(body_rows, list(tot_row)))
    )
  )
}


#' Make currency-conversion, sheet-mismatch, and review-gate audit bundle
#' @param cohort_ls Locked cohort results list containing `pipe_ls`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param target_curr_1L_chr Target currency code (default `"AUD"`).
#' @param target_yr_1L_chr Target price year (default `"2024"`).
#' @param flag_projected_idx_1L_lgl Logical; flag `Projected_*` index statuses as Medium.
#' @param flag_approx_ci_1L_lgl Logical; flag `SOCIETAL_CI_APPROX_GENERAL_INDEX` harmonisation as Medium.
#' @param extra_med_idx_fn Optional predicate taking the paper-level tibble and returning logical flags.
#' @return Named list with `row_tb`, `idx_tb`, `row_issues_tb`, `idx_issues_tb`, `gate_issues_tb`,
#'   `n_row_high`, `n_row_med`, `n_idx_high`, `n_idx_med`, and `target_lbl_1L`.
#' @export
make_currency_conv_ls <- function(cohort_ls,
                                  author_year_tb,
                                  target_curr_1L_chr        = "AUD",
                                  target_yr_1L_chr          = "2024",
                                  flag_projected_idx_1L_lgl = TRUE,
                                  flag_approx_ci_1L_lgl     = TRUE,
                                  extra_med_idx_fn          = NULL) {
  pipe_ls <- if (is.list(cohort_ls) && "pipe_ls" %in% names(cohort_ls)) cohort_ls[["pipe_ls"]] else list()
  vc_tb   <- pipe_ls[["visual_compare_tb"]]
  pc_tb   <- pipe_ls[["stage3_ls"]][["paper_conversion_tb"]]
  sr_tb   <- pipe_ls[["schema_report_tb"]]
  rg_ls   <- pipe_ls[["review_gates"]]

  target_lbl_1L <- paste(target_yr_1L_chr, target_curr_1L_chr)
  ext_col_lbl   <- sprintf("Extended Cost (%s)", target_lbl_1L)

  collapse_chr <- function(x, fallback_1L = NA_character_) {
    z <- sort(unique(as.character(x)))
    z <- z[!is.na(z) & nzchar(trimws(z))]
    if (length(z) > 0L) paste(z, collapse = "; ") else fallback_1L
  }
  collapse_fac <- function(x) {
    v <- suppressWarnings(as.numeric(x))
    v <- sort(unique(v[!is.na(v)]))
    if (length(v) > 0L) paste(formatC(v, format = "f", digits = 3L), collapse = "; ") else "—"
  }

  empty_issue_tb <- dplyr::tibble(
    Priority = character(0), Issue_Type = character(0), Study_ID = character(0),
    Ref_Code = character(0), What_We_Noticed = character(0), Suggested_Action = character(0)
  )

  row_tb         <- dplyr::tibble()
  row_issues_tb  <- empty_issue_tb
  idx_tb         <- dplyr::tibble()
  idx_issues_tb  <- empty_issue_tb
  n_row_high     <- 0L
  n_row_med      <- 0L
  n_idx_high     <- 0L
  n_idx_med      <- 0L

  has_vc <- !is.null(vc_tb) && is.data.frame(vc_tb) && nrow(vc_tb) > 0L && "Paper_id" %in% names(vc_tb)

  if (has_vc) {
    pid_chr  <- as.character(vc_tb[["Paper_id"]])
    sr_chr   <- get_safe_col_chr(vc_tb, ".summary_row_id", "")
    rev_stat <- dplyr::coalesce(get_safe_col_chr(vc_tb, "Reviewer_Conversion_Status", ""), "")
    qa_raw   <- dplyr::coalesce(get_safe_col_chr(vc_tb, "QA_Flags", ""), "")
    sc_stat  <- dplyr::coalesce(get_safe_col_chr(vc_tb, "Source_Comparison_Status", ""), "")
    fac_num  <- get_safe_col_num(vc_tb, "Conversion_Factor_Applied")
    src_curr <- get_safe_col_chr(vc_tb, "Source_Currency")
    src_py   <- get_safe_col_chr(vc_tb, "Source_Price_Year")

    # --- 3A. Row-level conversion / sheet mismatch flags ---
    row_prio <- dplyr::case_when(
      grepl("implausible|fail|error", rev_stat, ignore.case = TRUE) |
        grepl("REVIEWER_CONVERSION_IMPLAUSIBLE", qa_raw, fixed = TRUE) ~ "High - Check Source",
      grepl("minor|source_diff|warn", rev_stat, ignore.case = TRUE) |
        grepl("REVIEWER_CONVERSION_SOURCE_DIFF", qa_raw, fixed = TRUE) ~ "Medium - Review",
      TRUE ~ "OK"
    )

    sum_disp <- dplyr::coalesce(
      transform_clean_text_chr(get_safe_col_chr(vc_tb, "Raw_Sum_CE_2024")),
      transform_clean_text_chr(get_safe_col_chr(vc_tb, "Master_Orig_CE")),
      transform_clean_text_chr(get_safe_col_chr(vc_tb, "Master_Orig_Cost")),
      "—"
    )
    ext_disp <- dplyr::coalesce(
      transform_clean_text_chr(get_safe_col_chr(vc_tb, "Ext_Matched_CE")),
      transform_clean_text_chr(get_safe_col_chr(vc_tb, "Ext_Matched_Cost")),
      transform_clean_text_chr(get_safe_col_chr(vc_tb, "Raw_Ext_ICER")),
      transform_clean_text_chr(get_safe_col_chr(vc_tb, "Raw_Ext_Results")),
      "—"
    )

    audit_note <- paste0(
      ifelse(!is.na(src_curr) & nzchar(src_curr), paste0(src_curr, " ", dplyr::coalesce(src_py, "")), ""),
      ifelse(!is.na(fac_num), paste0(" | Factor ", formatC(fac_num, format = "f", digits = 3L)), ""),
      ifelse(nzchar(sc_stat), paste0(" | Sheet: ", sc_stat), ""),
      ifelse(nzchar(qa_raw),  paste0(" | QA: ", qa_raw), "")
    )
    audit_note <- sub("^\\s*\\|\\s*", "", trimws(audit_note))
    audit_note[!nzchar(audit_note)] <- "—"

    row_raw_tb <- dplyr::tibble(
      Study_ID     = pid_chr,
      Summary_Row  = paste0("Row ", sr_chr),
      Priority     = row_prio,
      Status_Raw   = ifelse(nzchar(rev_stat), rev_stat, ifelse(nzchar(qa_raw), qa_raw, row_prio)),
      Sum_Display  = sum_disp,
      Ext_Display  = ext_disp,
      Diff_Display = rep("—", nrow(vc_tb)),
      Note_Text    = audit_note
    ) |>
      dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
      dplyr::mutate(Author_Year = dplyr::coalesce(.data[["Author_Year"]], paste0("Study ", .data[["Study_ID"]])))

    n_row_high <- as.integer(sum(row_raw_tb[["Priority"]] == "High - Check Source"))
    n_row_med  <- as.integer(sum(row_raw_tb[["Priority"]] == "Medium - Review"))

    row_flagged_tb <- dplyr::filter(row_raw_tb, .data[["Priority"]] != "OK")
    if (nrow(row_flagged_tb) > 0L) {
      row_tb <- row_flagged_tb |>
        dplyr::arrange(
          dplyr::coalesce(match(.data[["Priority"]], c("High - Check Source", "Medium - Review")), 99L),
          .data[["Author_Year"]],
          .data[["Summary_Row"]]
        ) |>
        dplyr::transmute(
          Priority        = .data[["Priority"]],
          `Author / Year` = .data[["Author_Year"]],
          `Study ID`      = .data[["Study_ID"]],
          `Sheet Row`     = .data[["Summary_Row"]],
          `Check Status`  = .data[["Status_Raw"]],
          `Summary Sheet` = .data[["Sum_Display"]],
          .ext_col_tmp    = .data[["Ext_Display"]],
          `Diff (%)`      = .data[["Diff_Display"]],
          `Audit Note`    = .data[["Note_Text"]]
        )
      names(row_tb)[names(row_tb) == ".ext_col_tmp"] <- ext_col_lbl

      row_issues_tb <- dplyr::transmute(
        row_flagged_tb,
        Priority         = .data[["Priority"]],
        Issue_Type       = "Summary vs. Extended sheet mismatch",
        Study_ID         = .data[["Study_ID"]],
        Ref_Code         = .data[["Summary_Row"]],
        What_We_Noticed  = paste0("Conversion check flagged (", .data[["Status_Raw"]], "): ", .data[["Note_Text"]]),
        Suggested_Action = "Compare Summary and Extended extraction sheets and conversion factor against the published paper."
      )
    }
  }

  # --- 3B. Paper-level Currency / CPI / PPP index audit (stage3_ls$paper_conversion_tb + visual_compare_tb) ---
  vc_paper_tb <- if (has_vc) {
    dplyr::tibble(
      Study_ID  = as.character(vc_tb[["Paper_id"]]),
      Orig_Curr = get_safe_col_chr(vc_tb, "Source_Currency"),
      Orig_Yr   = get_safe_col_chr(vc_tb, "Source_Price_Year"),
      Tgt_Curr  = get_safe_col_chr(vc_tb, "Target_Currency"),
      Tgt_Yr    = get_safe_col_chr(vc_tb, "Target_Price_Year"),
      PY_Src    = get_safe_col_chr(vc_tb, "Price_Year_Source"),
      Conv_Type = get_safe_col_chr(vc_tb, "Conversion_Type"),
      Idx_Track = get_safe_col_chr(vc_tb, "Conversion_Index_Track"),
      CF_Src    = get_safe_col_chr(vc_tb, "Conversion_Factor_Source"),
      Harm_Flag = get_safe_col_chr(vc_tb, "Harmonisation_Flag"),
      VC_Fac    = get_safe_col_num(vc_tb, "Conversion_Factor_Applied")
    ) |>
      dplyr::group_by(.data[["Study_ID"]]) |>
      dplyr::summarise(
        VC_Orig_Curr = collapse_chr(.data[["Orig_Curr"]], NA_character_),
        VC_Orig_Yr   = collapse_chr(.data[["Orig_Yr"]],   NA_character_),
        VC_Tgt_Curr  = collapse_chr(.data[["Tgt_Curr"]],  NA_character_),
        VC_Tgt_Yr    = collapse_chr(.data[["Tgt_Yr"]],    NA_character_),
        PY_Src       = collapse_chr(.data[["PY_Src"]],    NA_character_),
        Conv_Type    = collapse_chr(.data[["Conv_Type"]], NA_character_),
        Idx_Track    = collapse_chr(.data[["Idx_Track"]], NA_character_),
        CF_Src       = collapse_chr(.data[["CF_Src"]],    NA_character_),
        Harm_Flag    = collapse_chr(.data[["Harm_Flag"]], NA_character_),
        VC_Fac_Disp  = collapse_fac(.data[["VC_Fac"]]),
        .groups      = "drop"
      )
  } else {
    dplyr::tibble(
      Study_ID = character(0), VC_Orig_Curr = character(0), VC_Orig_Yr = character(0),
      VC_Tgt_Curr = character(0), VC_Tgt_Yr = character(0), PY_Src = character(0),
      Conv_Type = character(0), Idx_Track = character(0), CF_Src = character(0),
      Harm_Flag = character(0), VC_Fac_Disp = character(0)
    )
  }

  has_pc <- !is.null(pc_tb) && is.data.frame(pc_tb) && nrow(pc_tb) > 0L && "Paper_id" %in% names(pc_tb)
  paper_tb <- if (has_pc) {
    h_fac <- get_safe_col_num(pc_tb, "Health_Combined_Factor")
    g_fac <- get_safe_col_num(pc_tb, "General_Combined_Factor")
    dplyr::tibble(
      Study_ID      = as.character(pc_tb[["Paper_id"]]),
      PC_Orig_Curr  = get_safe_col_chr(pc_tb, "Source_Currency"),
      PC_Orig_Yr    = get_safe_col_chr(pc_tb, "Source_Price_Year"),
      PC_Tgt_Curr   = get_safe_col_chr(pc_tb, "Target_Currency"),
      PC_Tgt_Yr     = get_safe_col_chr(pc_tb, "Target_Price_Year"),
      Health_Idx_St = get_safe_col_chr(pc_tb, "Health_Index_Status"),
      Gen_Idx_St    = get_safe_col_chr(pc_tb, "General_Index_Status"),
      Health_FB_Lgl = if ("Health_Index_Fallback_Lgl" %in% names(pc_tb)) {
        dplyr::coalesce(as.logical(pc_tb[["Health_Index_Fallback_Lgl"]]), FALSE)
      } else {
        rep(FALSE, nrow(pc_tb))
      },
      Adj_Dir       = get_safe_col_chr(pc_tb, "Adjustment_Direction"),
      CCEMG_Method  = get_safe_col_chr(pc_tb, "CCEMG_Method"),
      PC_Fac_Num    = dplyr::coalesce(h_fac, g_fac)
    ) |>
      dplyr::distinct(.data[["Study_ID"]], .keep_all = TRUE) |>
      dplyr::left_join(vc_paper_tb, by = "Study_ID") |>
      dplyr::mutate(
        Orig_Curr   = dplyr::coalesce(.data[["PC_Orig_Curr"]], .data[["VC_Orig_Curr"]], "Not stated"),
        Orig_Yr     = dplyr::coalesce(.data[["PC_Orig_Yr"]],   .data[["VC_Orig_Yr"]],   "Not stated"),
        Tgt_Curr    = dplyr::coalesce(.data[["PC_Tgt_Curr"]],  .data[["VC_Tgt_Curr"]],  target_curr_1L_chr),
        Tgt_Yr      = dplyr::coalesce(.data[["PC_Tgt_Yr"]],    .data[["VC_Tgt_Yr"]],    target_yr_1L_chr),
        Factor_Disp = dplyr::if_else(!is.na(.data[["PC_Fac_Num"]]), formatC(.data[["PC_Fac_Num"]], format = "f", digits = 3L), dplyr::coalesce(.data[["VC_Fac_Disp"]], "—"))
      )
  } else if (nrow(vc_paper_tb) > 0L) {
    vc_paper_tb |>
      dplyr::mutate(
        Orig_Curr     = dplyr::coalesce(.data[["VC_Orig_Curr"]], "Not stated"),
        Orig_Yr       = dplyr::coalesce(.data[["VC_Orig_Yr"]],   "Not stated"),
        Tgt_Curr      = dplyr::coalesce(.data[["VC_Tgt_Curr"]],  target_curr_1L_chr),
        Tgt_Yr        = dplyr::coalesce(.data[["VC_Tgt_Yr"]],    target_yr_1L_chr),
        Health_Idx_St = NA_character_,
        Gen_Idx_St    = NA_character_,
        Health_FB_Lgl = FALSE,
        Adj_Dir       = NA_character_,
        CCEMG_Method  = NA_character_,
        Factor_Disp   = dplyr::coalesce(.data[["VC_Fac_Disp"]], "—")
      )
  } else {
    dplyr::tibble()
  }

  if (nrow(paper_tb) > 0L) {
    paper_tb <- paper_tb |>
      dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
      dplyr::mutate(
        Author_Year = dplyr::coalesce(.data[["Author_Year"]], paste0("Study ", .data[["Study_ID"]])),
        Target_Lbl  = paste(.data[["Tgt_Yr"]], .data[["Tgt_Curr"]])
      )

    extra_med_lgl <- if (is.function(extra_med_idx_fn)) {
      dplyr::coalesce(as.logical(extra_med_idx_fn(paper_tb)), FALSE)
    } else {
      rep(FALSE, nrow(paper_tb))
    }

    h_st   <- dplyr::coalesce(paper_tb[["Health_Idx_St"]], "")
    g_st   <- dplyr::coalesce(paper_tb[["Gen_Idx_St"]],    "")
    cf_src <- dplyr::coalesce(paper_tb[["CF_Src"]],        "")
    h_flag <- dplyr::coalesce(paper_tb[["Harm_Flag"]],     "")

    is_idx_high <- grepl("missing|fail|error", h_st, ignore.case = TRUE) |
      grepl("missing|fail|error", g_st, ignore.case = TRUE) |
      grepl("pending|missing|fail|error", cf_src, ignore.case = TRUE)
    is_proj_med <- isTRUE(flag_projected_idx_1L_lgl) &
      (grepl("projected", h_st, ignore.case = TRUE) | grepl("projected", g_st, ignore.case = TRUE))
    is_appr_med <- isTRUE(flag_approx_ci_1L_lgl) &
      grepl("SOCIETAL_CI_APPROX_GENERAL_INDEX", h_flag, fixed = TRUE)

    idx_raw_tb <- paper_tb |>
      dplyr::mutate(
        Priority = dplyr::case_when(
          is_idx_high                 ~ "High - Check Source",
          is_proj_med | is_appr_med   ~ "Medium - Review",
          extra_med_lgl               ~ "Medium - Review",
          TRUE                        ~ "OK"
        ),
        Flag_Text = dplyr::case_when(
          grepl("missing", h_st, ignore.case = TRUE) | grepl("pending", cf_src, ignore.case = TRUE) ~ "Missing official PPP/CPI",
          is_proj_med & grepl("projected", h_st, ignore.case = TRUE) ~ gsub("_", " ", h_st, fixed = TRUE),
          is_proj_med                                                ~ gsub("_", " ", g_st, fixed = TRUE),
          is_appr_med                                                ~ "Societal CI approx (general index)",
          extra_med_lgl                                              ~ "Custom index review flag",
          TRUE                                                       ~ "OK"
        ),
        Note_Text = trimws(paste0(
          ifelse(!is.na(.data[["Adj_Dir"]]),   paste0("Dir: ", .data[["Adj_Dir"]]), ""),
          ifelse(!is.na(.data[["Conv_Type"]]), paste0(" | Type: ", .data[["Conv_Type"]]), ""),
          ifelse(!is.na(.data[["PY_Src"]]),    paste0(" | Price yr src: ", .data[["PY_Src"]]), ""),
          ifelse(!is.na(.data[["Idx_Track"]]), paste0(" | Track: ", .data[["Idx_Track"]]), ""),
          ifelse(.data[["Health_FB_Lgl"]],     " | Health index fallback used", ""),
          ifelse(!is.na(.data[["Harm_Flag"]]), paste0(" | Harmonisation: ", .data[["Harm_Flag"]]), "")
        ))
      ) |>
      dplyr::mutate(Note_Text = sub("^\\s*\\|\\s*", "", .data[["Note_Text"]]))

    n_idx_high <- as.integer(sum(idx_raw_tb[["Priority"]] == "High - Check Source"))
    n_idx_med  <- as.integer(sum(idx_raw_tb[["Priority"]] == "Medium - Review"))

    idx_tb <- idx_raw_tb |>
      dplyr::arrange(
        dplyr::coalesce(match(.data[["Priority"]], c("High - Check Source", "Medium - Review", "OK")), 99L),
        .data[["Author_Year"]]
      ) |>
      dplyr::transmute(
        `Index Flag`        = .data[["Priority"]],
        `Author / Year`     = .data[["Author_Year"]],
        `Study ID`          = .data[["Study_ID"]],
        `Original Currency` = .data[["Orig_Curr"]],
        `Price Year`        = .data[["Orig_Yr"]],
        `Target Basis`      = .data[["Target_Lbl"]],
        `Conversion Factor` = .data[["Factor_Disp"]],
        `Flag Detail`       = .data[["Flag_Text"]],
        `Notes`             = ifelse(nzchar(.data[["Note_Text"]]), .data[["Note_Text"]], "—")
      )

    idx_flagged <- dplyr::filter(idx_raw_tb, .data[["Priority"]] != "OK")
    if (nrow(idx_flagged) > 0L) {
      idx_issues_tb <- dplyr::transmute(
        idx_flagged,
        Priority         = .data[["Priority"]],
        Issue_Type       = "Currency / CPI / PPP index flag",
        Study_ID         = .data[["Study_ID"]],
        Ref_Code         = "Conversion",
        What_We_Noticed  = paste0(.data[["Orig_Curr"]], " (", .data[["Orig_Yr"]], ") -> ", .data[["Target_Lbl"]], ": ", .data[["Flag_Text"]], " — ", .data[["Note_Text"]]),
        Suggested_Action = "Confirm original currency, price year, and PPP/CPI conversion factor against the source paper."
      )
    }
  }

  # --- Generic schema_report_tb + review_gates warnings for Tab 2 ---
  gate_list <- list()

  if (!is.null(sr_tb) && is.data.frame(sr_tb) && nrow(sr_tb) > 0L && "Status" %in% names(sr_tb)) {
    sr_warn <- dplyr::filter(
      sr_tb,
      grepl("warn|fail|err", dplyr::coalesce(as.character(.data[["Status"]]), ""), ignore.case = TRUE)
    )
    if (nrow(sr_warn) > 0L) {
      sr_rows <- lapply(seq_len(nrow(sr_warn)), function(i) {
        can_1L <- dplyr::coalesce(as.character(sr_warn[["Canonical"]][i]), "Schema check")
        sht_1L <- dplyr::coalesce(as.character(sr_warn[["Sheet"]][i]),     "schema")
        req_l  <- dplyr::coalesce(as.logical(sr_warn[["Required"]][i]),    FALSE)
        mc_raw <- dplyr::coalesce(as.character(sr_warn[["Matched_Col"]][i]), "")
        toks   <- trimws(unlist(strsplit(mc_raw, ",", fixed = TRUE)))
        toks   <- toks[nzchar(toks)]
        is_ids <- length(toks) > 0L && all(grepl("^\\d+\\z", toks, perl = TRUE))
        is_cit <- grepl("author_year", can_1L, ignore.case = TRUE)
        prio_1 <- if (isTRUE(req_l) || is_cit) "High - Check Source" else "Medium - Review"
        if (is_ids) {
          dplyr::tibble(
            Priority         = rep(prio_1, length(toks)),
            Issue_Type       = rep(paste0("Schema warning: ", gsub("_", " ", can_1L, fixed = TRUE)), length(toks)),
            Study_ID         = toks,
            Ref_Code         = rep(if (is_cit) "Citation" else "Schema", length(toks)),
            What_We_Noticed  = rep(sprintf("Cross-sheet check '%s' (%s) flagged study ID %s.", can_1L, sht_1L, mc_raw), length(toks)),
            Suggested_Action = rep("Reconcile metadata and extraction sheets against the published paper.", length(toks))
          )
        } else {
          dplyr::tibble(
            Priority         = prio_1,
            Issue_Type       = paste0("Schema warning: ", gsub("_", " ", can_1L, fixed = TRUE)),
            Study_ID         = "ALL",
            Ref_Code         = "Schema",
            What_We_Noticed  = sprintf("Schema check '%s' (%s) returned WARNING (%s).", can_1L, sht_1L, ifelse(nzchar(mc_raw), mc_raw, "check sheet")),
            Suggested_Action = "Inspect extraction sheet headers and cross-sheet parity."
          )
        }
      })
      gate_list[["schema"]] <- dplyr::bind_rows(sr_rows)
    }
  }

  g1_tb <- rg_ls[["gate1_ontology_and_grain"]][["warning_queue_tb"]]
  if (!is.null(g1_tb) && is.data.frame(g1_tb) && nrow(g1_tb) > 0L && "Paper_id" %in% names(g1_tb)) {
    sr_v <- get_safe_col_chr(g1_tb, ".summary_row_id")
    iv_v <- dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(g1_tb, "Final_Intervention")), "Not stated")
    cp_v <- dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(g1_tb, "Final_Comparator")),   "Not stated")
    gate_list[["gate1"]] <- dplyr::tibble(
      Priority         = "Medium - Review",
      Issue_Type       = "Ontology / grain warning (Gate 1)",
      Study_ID         = as.character(g1_tb[["Paper_id"]]),
      Ref_Code         = ifelse(!is.na(sr_v) & nzchar(sr_v), paste0("Row ", sr_v), "Gate 1"),
      What_We_Noticed  = paste0("Gate 1 warning queue flagged comparison: ", iv_v, " vs. ", cp_v, "."),
      Suggested_Action = "Verify perspective, horizon, and arm granularity in the source extraction sheet."
    )
  }

  g2_tb <- rg_ls[["gate2_extraction_qa"]][["flagged_audit_tb"]]
  if (!is.null(g2_tb) && is.data.frame(g2_tb) && nrow(g2_tb) > 0L && "Paper_id" %in% names(g2_tb)) {
    qa_v  <- dplyr::coalesce(get_safe_col_chr(g2_tb, "QA_Flags", ""), "")
    g2_tb <- g2_tb[!grepl("REVIEWER_CONVERSION_", qa_v, fixed = TRUE), , drop = FALSE]
    if (nrow(g2_tb) > 0L) {
      sr_v <- get_safe_col_chr(g2_tb, ".summary_row_id")
      qa_k <- dplyr::coalesce(get_safe_col_chr(g2_tb, "QA_Flags"), "QA flag")
      gate_list[["gate2"]] <- dplyr::tibble(
        Priority         = "Medium - Review",
        Issue_Type       = "Extraction QA tie / ambiguity (Gate 2)",
        Study_ID         = as.character(g2_tb[["Paper_id"]]),
        Ref_Code         = ifelse(!is.na(sr_v) & nzchar(sr_v), paste0("Row ", sr_v), "Gate 2"),
        What_We_Noticed  = paste0("Summary-to-Extended matching flagged: ", qa_k, "."),
        Suggested_Action = "Confirm the matched Extended sheet row corresponds to the right arm and outcome."
      )
    }
  }

  g3_tb <- rg_ls[["gate3_pricing_meta"]][["pricing_issues_tb"]]
  if (!is.null(g3_tb) && is.data.frame(g3_tb) && nrow(g3_tb) > 0L && "Paper_id" %in% names(g3_tb)) {
    c_src  <- dplyr::coalesce(get_safe_col_chr(g3_tb, "Currency_Source"), "")
    p_src  <- dplyr::coalesce(get_safe_col_chr(g3_tb, "Price_Year_Source"), "")
    py_mis <- if ("Price_Year_Mismatch_Lgl" %in% names(g3_tb)) {
      dplyr::coalesce(as.logical(g3_tb[["Price_Year_Mismatch_Lgl"]]), FALSE)
    } else {
      rep(FALSE, nrow(g3_tb))
    }
    ev_v <- dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(g3_tb, "Price_Year_Evidence")), "—")
    is_g3_hi <- (c_src == "Missing") | py_mis
    gate_list[["gate3"]] <- dplyr::tibble(
      Priority         = ifelse(is_g3_hi, "High - Check Source", "Medium - Review"),
      Issue_Type       = "Pricing metadata issue (Gate 3)",
      Study_ID         = as.character(g3_tb[["Paper_id"]]),
      Ref_Code         = "Pricing",
      What_We_Noticed  = paste0(
        "Currency src: ", ifelse(nzchar(c_src), c_src, "—"),
        " | Price yr src: ", ifelse(nzchar(p_src), p_src, "—"),
        " | Evidence: ", ev_v
      ),
      Suggested_Action = "Confirm source currency and price year in the paper / extraction sheet."
    )
  }

  gate_issues_tb <- if (length(gate_list) > 0L) dplyr::bind_rows(gate_list) else empty_issue_tb

  list(
    row_tb         = row_tb,
    idx_tb         = idx_tb,
    row_issues_tb  = row_issues_tb,
    idx_issues_tb  = idx_issues_tb,
    gate_issues_tb = gate_issues_tb,
    n_row_high     = n_row_high,
    n_row_med      = n_row_med,
    n_idx_high     = n_idx_high,
    n_idx_med      = n_idx_med,
    target_lbl_1L  = target_lbl_1L
  )
}

#' Make unified Data Input Issues queue (library-ready; accepts optional manual notes)
#' @param base_tb Reviewer base tibble from `transform_reviewer_base_tb()`.
#' @param conv_ls Output from `make_currency_conv_ls()`.
#' @param author_year_tb One-row-per-study Author / Year lookup.
#' @param manual_notes_tb Optional project-specific tibble of logged review notes with columns:
#'   `Priority`, `Issue_Type`, `Study_ID`, `Ref_Code`, `What_We_Noticed`, `Suggested_Action`.
#' @param flag_citation_diffs_1L_lgl Logical; automatically flag studies where metadata and
#'   source-sheet `Author_Year` strings differ.
#' @param exclude_issue_type_1L_chr Issue-type label for rows flagged by `Is_Excluded_Interv_lgl`.
#' @return Sorted reviewer-facing triage tibble.
#' @export
make_data_input_issues_tb <- function(base_tb,
                                      conv_ls,
                                      author_year_tb,
                                      manual_notes_tb            = NULL,
                                      flag_citation_diffs_1L_lgl = TRUE,
                                      exclude_issue_type_1L_chr  = "Medication-only intervention (excluded)") {
  req_cols <- c("Priority", "Issue_Type", "Study_ID", "Ref_Code", "What_We_Noticed", "Suggested_Action")
  notes_list <- list()

  if (!is.null(manual_notes_tb) && is.data.frame(manual_notes_tb) && nrow(manual_notes_tb) > 0L) {
    miss_cols <- setdiff(req_cols, names(manual_notes_tb))
    if (length(miss_cols) > 0L) {
      stop("`manual_notes_tb` is missing required column(s): ", paste(miss_cols, collapse = ", "), call. = FALSE)
    }
    notes_list[[length(notes_list) + 1L]] <- dplyr::mutate(
      dplyr::select(manual_notes_tb, dplyr::all_of(req_cols)),
      dplyr::across(dplyr::everything(), as.character)
    )
  }

  if (isTRUE(flag_citation_diffs_1L_lgl) &&
      all(c("Author_Year_Meta", "Author_Year_Src") %in% names(author_year_tb))) {
    cit_diff <- author_year_tb |>
      dplyr::filter(
        !is.na(.data[["Author_Year_Meta"]]),
        !is.na(.data[["Author_Year_Src"]]),
        stringr::str_squish(.data[["Author_Year_Meta"]]) != stringr::str_squish(.data[["Author_Year_Src"]])
      )
    if (nrow(cit_diff) > 0L) {
      notes_list[[length(notes_list) + 1L]] <- dplyr::transmute(
        cit_diff,
        Priority         = "High - Check Source",
        Issue_Type       = "Citation mismatch",
        Study_ID         = as.character(.data[["Study_ID"]]),
        Ref_Code         = "Citation",
        What_We_Noticed  = sprintf("Metadata table lists '%s', while extraction sheet lists '%s'.",
                                   .data[["Author_Year_Meta"]], .data[["Author_Year_Src"]]),
        Suggested_Action = "Verify the preferred Author / Year citation so report tables and references match."
      )
    }
  }

  manual_tb <- if (length(notes_list) > 0L) {
    dplyr::bind_rows(notes_list)
  } else {
    dplyr::tibble(
      Priority = character(0), Issue_Type = character(0), Study_ID = character(0),
      Ref_Code = character(0), What_We_Noticed = character(0), Suggested_Action = character(0)
    )
  }

  ctx_lookup <- function(id_1L) {
    sub <- dplyr::filter(base_tb, .data[["Study_ID"]] == id_1L)
    ay  <- get_first_nonblank_chr(
      author_year_tb[["Author_Year"]][author_year_tb[["Study_ID"]] == id_1L],
      paste0("Study ", id_1L)
    )
    if (nrow(sub) == 0L) {
      return(list(ay = ay, comp = "Whole study", persp = "—", hor = "—", ext = "—"))
    }
    src_vals <- sub[["Source_Extract"]]
    exts     <- unique(src_vals[!is.na(src_vals) & src_vals != "—"])
    list(
      ay    = ay,
      comp  = paste(utils::head(sort(unique(sub[["Comparison"]])), 2L), collapse = "; "),
      persp = paste(sort(unique(sub[["Perspective"]])), collapse = ", "),
      hor   = paste(utils::head(sort(unique(sub[["Time_Horizon"]])), 2L), collapse = ", "),
      ext   = if (length(exts) > 0L) exts[1L] else "—"
    )
  }

  enrich_study_issues <- function(tb_in, origin_1L) {
    if (is.null(tb_in) || !is.data.frame(tb_in) || nrow(tb_in) == 0L) return(dplyr::tibble())
    ctx_res <- lapply(tb_in[["Study_ID"]], ctx_lookup)
    tb_in |>
      dplyr::mutate(
        Author_Year         = vapply(ctx_res, `[[`, character(1L), "ay"),
        Comparison          = dplyr::if_else(dplyr::coalesce(.data[["Ref_Code"]] == "Citation", FALSE), "Whole study (citation)", vapply(ctx_res, `[[`, character(1L), "comp")),
        Perspective         = dplyr::if_else(dplyr::coalesce(.data[["Ref_Code"]] == "Citation", FALSE), "All", vapply(ctx_res, `[[`, character(1L), "persp")),
        Time_Horizon        = dplyr::if_else(dplyr::coalesce(.data[["Ref_Code"]] == "Citation", FALSE), "All", vapply(ctx_res, `[[`, character(1L), "hor")),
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
        Origin              = origin_1L
      )
  }

  gate_raw_tb <- conv_ls[["gate_issues_tb"]]
  if (!is.null(gate_raw_tb) && is.data.frame(gate_raw_tb) && nrow(gate_raw_tb) > 0L && nrow(manual_tb) > 0L) {
    cit_ids <- manual_tb[["Study_ID"]][dplyr::coalesce(manual_tb[["Ref_Code"]] == "Citation", FALSE)]
    if (length(cit_ids) > 0L) {
      gate_raw_tb <- dplyr::filter(
        gate_raw_tb,
        !(dplyr::coalesce(.data[["Ref_Code"]] == "Citation", FALSE) & .data[["Study_ID"]] %in% cit_ids)
      )
    }
  }

  manual_full_tb <- enrich_study_issues(manual_tb,                "Logged Review Note")
  comp_issues_tb <- enrich_study_issues(conv_ls[["row_issues_tb"]], "Sheet Mismatch")
  idx_issues_tb  <- enrich_study_issues(conv_ls[["idx_issues_tb"]], "Conversion Index")
  gate_full_tb   <- enrich_study_issues(gate_raw_tb,                "Auto Extraction Check")

  # Dynamic row-level extraction / parsing flags derived directly from base_tb
  make_dyn_block <- function(sub_tb, prio_1L, type_1L, noticed_chr, action_1L) {
    if (nrow(sub_tb) == 0L) return(dplyr::tibble())
    dplyr::transmute(
      sub_tb,
      Priority            = prio_1L,
      Origin              = "Auto Extraction Check",
      Issue_Type          = type_1L,
      Author_Year         = .data[["Author_Year"]],
      Study_ID            = .data[["Study_ID"]],
      Ref_Code            = .data[["Sheet_Row"]],
      Comparison          = .data[["Comparison"]],
      Perspective         = .data[["Perspective"]],
      Time_Horizon        = .data[["Time_Horizon"]],
      Extracted_Result    = .data[["Extracted_Result"]],
      Reviewer_Verdict    = .data[["Reviewer_Verdict"]],
      Auto_Verdict        = .data[["Auto_Verdict"]],
      What_We_Noticed     = noticed_chr,
      Suggested_Action    = action_1L,
      Source_Extract      = .data[["Source_Extract"]],
      N_Dropped_Tier0_int = .data[["N_Dropped_Tier0_int"]],
      N_Dropped_Tier1_int = .data[["N_Dropped_Tier1_int"]],
      N_Dropped_Tier2_int = .data[["N_Dropped_Tier2_int"]],
      Interv_View_Lbl     = .data[["Interv_View_Lbl"]],
      Primary_View_Lbl    = .data[["Primary_View_Lbl"]],
      Priority_View_Lbl   = .data[["Priority_View_Lbl"]],
      Record_Tier_Key     = .data[["Record_Tier_Key"]]
    )
  }

  excl_sub <- dplyr::filter(base_tb, .data[["Is_Excluded_Interv_lgl"]])
  neg_sub  <- dplyr::filter(base_tb, !.data[["Is_Excluded_Interv_lgl"]], .data[["Review_Status"]] == "Action: Check negative ICER sign")
  rng_sub  <- dplyr::filter(base_tb, !.data[["Is_Excluded_Interv_lgl"]], .data[["Range_In_CI_lgl"]])
  prb_sub  <- dplyr::filter(base_tb, !.data[["Is_Excluded_Interv_lgl"]], .data[["Prob_Missed_lgl"]])
  unt_sub  <- dplyr::filter(base_tb, !.data[["Is_Excluded_Interv_lgl"]], .data[["Review_Status"]] == "Action: Confirm outcome unit")
  blk_sub  <- dplyr::filter(base_tb, !.data[["Is_Excluded_Interv_lgl"]], .data[["Extracted_Result"]] == "(blank)")

  keep_cols <- c(
    "Priority", "Origin", "Issue_Type", "Author_Year", "Study_ID", "Ref_Code",
    "Comparison", "Perspective", "Time_Horizon", "Extracted_Result",
    "Reviewer_Verdict", "Auto_Verdict", "What_We_Noticed", "Suggested_Action",
    "Source_Extract", "N_Dropped_Tier0_int", "N_Dropped_Tier1_int", "N_Dropped_Tier2_int",
    "Interv_View_Lbl", "Primary_View_Lbl", "Priority_View_Lbl", "Record_Tier_Key"
  )

  empty_schema <- dplyr::tibble(
    Priority = character(0), Origin = character(0), Issue_Type = character(0),
    Author_Year = character(0), Study_ID = character(0), Ref_Code = character(0),
    Comparison = character(0), Perspective = character(0), Time_Horizon = character(0),
    Extracted_Result = character(0), Reviewer_Verdict = character(0), Auto_Verdict = character(0),
    What_We_Noticed = character(0), Suggested_Action = character(0), Source_Extract = character(0),
    N_Dropped_Tier0_int = integer(0), N_Dropped_Tier1_int = integer(0), N_Dropped_Tier2_int = integer(0),
    Interv_View_Lbl = character(0), Primary_View_Lbl = character(0), Priority_View_Lbl = character(0),
    Record_Tier_Key = character(0)
  )

  dyn_tb <- dplyr::bind_rows(
    empty_schema,
    make_dyn_block(
      excl_sub, "High - Check Source", exclude_issue_type_1L_chr,
      paste0("Intervention '", excl_sub[["Intervention"]], "' matched out-of-scope exclusion criteria and was removed from 1/Interv, 1/Comp, and Priority tiers."),
      "Confirm this arm is out of scope; if it includes a non-medication component, clarify the intervention label in the extraction sheet."
    ),
    make_dyn_block(
      neg_sub, "High - Check Source", "Negative ICER sign ambiguous",
      neg_sub[["Why_Flagged"]],
      "Check paper to confirm whether the negative ICER reflects cost-saving (Dominant) or worse outcomes (Dominated / south-west quadrant)."
    ),
    make_dyn_block(
      blk_sub, "High - Check Source", "Blank extracted result",
      "Extracted result text is blank for this row.",
      "Verify whether a numeric or qualitative result exists in the original summary cell or paper."
    ),
    make_dyn_block(
      rng_sub, "Medium - Review", "Range parsed as 95% CI",
      "Text contains 'X to Y' without explicit CI/CrI wording; parser read the endpoints as a 95% CI.",
      "Verify in paper whether the range is a 95% CI or a sensitivity/subgroup range."
    ),
    make_dyn_block(
      prb_sub, "Medium - Review", "Probability in text not parsed",
      "Result text mentions probability/chance, but no numeric CE probability was parsed into the structured column.",
      "Check original summary cell and confirm whether a CEAC probability should be extracted."
    ),
    make_dyn_block(
      unt_sub, "Medium - Review", "Outcome unit not detected",
      "Outcome measure (e.g., QALY/DALY vs. clinical unit) could not be inferred from structured columns or result text.",
      "Confirm the denominator unit in the extraction sheet so automated WTP thresholds can apply where appropriate."
    )
  )

  prio_ord <- c("High - Check Source", "Medium - Review", "Low - Info / Resolved")
  orig_ord <- c("Logged Review Note", "Sheet Mismatch", "Conversion Index", "Auto Extraction Check")

  out_tb <- dplyr::bind_rows(
    if (nrow(manual_full_tb) > 0L) dplyr::select(manual_full_tb, dplyr::all_of(keep_cols)) else dplyr::tibble(),
    if (nrow(comp_issues_tb) > 0L) dplyr::select(comp_issues_tb, dplyr::all_of(keep_cols)) else dplyr::tibble(),
    if (nrow(idx_issues_tb)  > 0L) dplyr::select(idx_issues_tb,  dplyr::all_of(keep_cols)) else dplyr::tibble(),
    if (nrow(gate_full_tb)   > 0L) dplyr::select(gate_full_tb,   dplyr::all_of(keep_cols)) else dplyr::tibble(),
    dyn_tb
  ) |>
    dplyr::mutate(
      .pord = dplyr::coalesce(match(.data[["Priority"]], prio_ord), 99L),
      .oord = dplyr::coalesce(match(.data[["Origin"]],   orig_ord), 99L)
    ) |>
    dplyr::arrange(.data[[".pord"]], .data[[".oord"]], .data[["Issue_Type"]], .data[["Author_Year"]], .data[["Ref_Code"]]) |>
    dplyr::select(-".pord", -".oord") |>
    dplyr::rename(
      `Flag Source`                              = "Origin",
      `Issue Type`                               = "Issue_Type",
      `Author / Year`                            = "Author_Year",
      `Study ID`                                 = "Study_ID",
      `Sheet Row / Ref`                          = "Ref_Code",
      `Comparison (Intervention vs. Comparator)` = "Comparison",
      `Time Horizon`                             = "Time_Horizon",
      `Extracted Result`                         = "Extracted_Result",
      `Reviewer Verdict`                         = "Reviewer_Verdict",
      `Auto Verdict`                             = "Auto_Verdict",
      `What We Noticed`                          = "What_We_Noticed",
      `Suggested Action`                         = "Suggested_Action",
      `Original Summary Cell`                    = "Source_Extract",
      `Primary (1/Interv)`                       = "Interv_View_Lbl",
      `Primary (1/Comp)`                         = "Primary_View_Lbl",
      `In Priority Set`                          = "Priority_View_Lbl"
    )

  out_tb
}

#' Run objective data & extraction QA checks for Report 2
#'
#' Ignores CE_Needs_Escalation_lgl == TRUE as a contradiction.
#'
#' @param cohort_ce_ls Output from make_cohort_ce_results_ls().
#' @param cohort_1L_chr "Australia" or "International".
#' @param aus_class_tb Optional ingested_ls$aus_classifications_tb (Australia only).
#' @return Tidy one-row-per-issue tibble.
#' @export
make_data_qa_flags_tb <- function(cohort_ce_ls,
                                  cohort_1L_chr,
                                  aus_class_tb = NULL) {
  tb <- cohort_ce_ls$classified_tb
  flags_ls <- list()

  add_flag <- function(df, rule_1L_chr, severity_1L_chr, evidence_chr, action_1L_chr,
                       source_1L_chr = "classified_tb") {
    if (is.null(df) || nrow(df) == 0L) return(invisible(NULL))
    pid <- if ("Paper_id" %in% names(df)) as.character(df$Paper_id) else rep(NA_character_, nrow(df))
    ay  <- if ("Author_Year" %in% names(df)) as.character(df$Author_Year) else rep(NA_character_, nrow(df))
    flags_ls[[length(flags_ls) + 1L]] <<- tibble::tibble(
      Cohort          = cohort_1L_chr,
      Source          = source_1L_chr,
      Paper_id        = pid,
      Author_Year     = ay,
      Rule_Name       = rule_1L_chr,
      Severity        = severity_1L_chr,
      Evidence_Text   = as.character(evidence_chr),
      Suggested_Check = action_1L_chr
    )
  }

  has_cols <- function(cols) all(cols %in% names(tb))

  # 1. Concatenated intervention arms ("|") & comparator mismatch cues
  if (has_cols(c("Final_Intervention", "Final_Result_Text"))) {
    hit_pipe <- grepl("\\|", dplyr::coalesce(tb$Final_Intervention, ""))
    if (any(hit_pipe)) {
      d <- tb[hit_pipe, , drop = FALSE]
      add_flag(
        d, "Concatenated_Arm_Text", "Defect",
        substr(d$Final_Intervention, 1, 140),
        "Split merged arm text into separate comparison rows so exclusion filters do not drop valid arms."
      )
    }

    hit_comp <- grepl("compared to", dplyr::coalesce(tb$Final_Result_Text, ""), ignore.case = TRUE) &
      grepl("no treatment|not reported", dplyr::coalesce(tb$Final_Comparator, ""), ignore.case = TRUE)
    if (any(hit_comp)) {
      d <- tb[hit_comp, , drop = FALSE]
      add_flag(
        d, "Comparator_Text_Mismatch", "Defect",
        paste0("Comparator: [", d$Final_Comparator, "] | Text: ", substr(d$Final_Result_Text, 1, 100)),
        "Confirm active comparator inside Final_Result_Text matches Final_Comparator column."
      )
    }
  }

  # 2. "Not reported" text carrying a directional verdict
  if (has_cols(c("Final_Result_Text", "CE_Classification"))) {
    hit_nr <- grepl("^\\s*not reported\\s*$", dplyr::coalesce(tb$Final_Result_Text, ""), ignore.case = TRUE) &
      tb$CE_Classification %in% c("CE", "Not CE", "Marginally CE")
    if (any(hit_nr)) {
      d <- tb[hit_nr, , drop = FALSE]
      add_flag(
        d, "Not_Reported_With_Verdict", "Defect",
        paste0("Text: [", d$Final_Result_Text, "] | Verdict: [", d$CE_Classification, "]"),
        "Verify whether arm inherited a sibling row's CE code during multi-arm expansion."
      )
    }
  }

  # 3. Suspicious "Dominant" text not classified CE (excluding escalated rows)
  if (has_cols(c("Final_Result_Text", "CE_Classification"))) {
    esc_lgl <- if ("CE_Needs_Escalation_lgl" %in% names(tb)) {
      dplyr::coalesce(tb$CE_Needs_Escalation_lgl, FALSE)
    } else {
      rep(FALSE, nrow(tb))
    }
    hit_dom <- grepl("\\bdominant\\b", dplyr::coalesce(tb$Final_Result_Text, ""), ignore.case = TRUE) &
      !grepl("\\bdominated\\b", dplyr::coalesce(tb$Final_Result_Text, ""), ignore.case = TRUE) &
      !esc_lgl &
      !is.na(tb$CE_Classification) &
      tb$CE_Classification != "CE"
    if (any(hit_dom)) {
      d <- tb[hit_dom, , drop = FALSE]
      add_flag(
        d, "Dominant_Text_Non_CE_Active", "Defect",
        paste0("Verdict: [", d$CE_Classification, "] | Text: ", substr(d$Final_Result_Text, 1, 110)),
        "Check multi-arm CE_Code_Raw alignment (text says Dominant, active verdict is not CE)."
      )
    }
  }

  # 4. Unit-scale parse traps (e.g., "0.1" parsed from "$ per 0.1-point improvement")
  if (has_cols(c("Cost_Effectiveness_Value", "Final_Result_Text"))) {
    val <- suppressWarnings(as.numeric(tb$Cost_Effectiveness_Value))
    txt <- dplyr::coalesce(tb$Final_Result_Text, "")
    hit_parse <- !is.na(val) & abs(val) > 0 & abs(val) < 10 &
      grepl("per\\s*0?\\.?\\d+[- ]?point|cost[- ]?saving|dominated", txt, ignore.case = TRUE)
    if (any(hit_parse)) {
      d <- tb[hit_parse, , drop = FALSE]
      add_flag(
        d, "Suspicious_Small_Numeric_Parse", "Defect",
        paste0("Parsed value: ", d$Cost_Effectiveness_Value, " | Text: ", substr(d$Final_Result_Text, 1, 100)),
        "Inspect regex extraction; small number likely parsed from denominator wording."
      )
    }
  }

  # 5. Multiple WTP thresholds quoted within the same paper (e.g., $50k and $64k)
  if (has_cols(c("Paper_id", "Final_Result_Text"))) {
    wtp_tb <- tb |>
      dplyr::mutate(
        .wtp_hits = stringr::str_extract_all(
          dplyr::coalesce(.data$Final_Result_Text, ""),
          stringr::regex("at\\s*(?:A|US|GB|NZ|C)?\\$?\\s*\\d{2,3},000", ignore_case = TRUE)
        )
      ) |>
      dplyr::group_by(.data$Paper_id) |>
      dplyr::summarise(
        Author_Year = dplyr::first(dplyr::coalesce(.data$Author_Year, NA_character_)),
        wtps = paste(sort(unique(gsub("\\s+", "", tolower(unlist(.data$.wtp_hits))))), collapse = "; "),
        n_wtp = length(unique(gsub("\\s+", "", tolower(unlist(.data$.wtp_hits))))),
        .groups = "drop"
      ) |>
      dplyr::filter(.data$n_wtp > 1L)
    if (nrow(wtp_tb) > 0L) {
      add_flag(
        wtp_tb, "Mixed_WTP_Thresholds_In_Paper", "Investigate",
        paste0("Thresholds in text: ", wtp_tb$wtps),
        "Verify source paper evaluates different WTP thresholds across arms or if one is a typo."
      )
    }
  }

  # 6. Cross-row point-estimate == CI-bound coincidence (catches shifted Excel cells, e.g., Paper 549)
  if (has_cols(c("Paper_id", "Cost_Effectiveness_Value", "CE_CI_Lower", "CE_CI_Upper"))) {
    num_tb <- tb |>
      dplyr::mutate(.rid = dplyr::row_number()) |>
      dplyr::filter(!is.na(.data$Cost_Effectiveness_Value), abs(.data$Cost_Effectiveness_Value) >= 1000)
    ci_hits <- list()
    if (nrow(num_tb) > 0L) {
      for (pid_1L in unique(num_tb$Paper_id)) {
        sub_df <- num_tb[num_tb$Paper_id == pid_1L, , drop = FALSE]
        if (nrow(sub_df) < 2L) next
        for (i in seq_len(nrow(sub_df))) {
          v_i <- signif(sub_df$Cost_Effectiveness_Value[i], 4)
          others <- sub_df[-i, , drop = FALSE]
          lo_hit <- which(!is.na(others$CE_CI_Lower) & signif(others$CE_CI_Lower, 4) == v_i)
          hi_hit <- which(!is.na(others$CE_CI_Upper) & signif(others$CE_CI_Upper, 4) == v_i)
          if (length(lo_hit) > 0L || length(hi_hit) > 0L) {
            ci_hits[[length(ci_hits) + 1L]] <- tibble::tibble(
              Paper_id    = pid_1L,
              Author_Year = dplyr::coalesce(sub_df$Author_Year[i], NA_character_),
              Evidence    = paste0(
                "Point ", sub_df$Cost_Effectiveness_Value[i],
                " (", substr(dplyr::coalesce(sub_df$Final_Intervention[i], ""), 1, 24), ")",
                " matches another row's CI bound in same paper."
              )
            )
          }
        }
      }
    }
    if (length(ci_hits) > 0L) {
      ch <- dplyr::bind_rows(ci_hits)
      add_flag(
        ch, "Point_Matches_Other_Row_CI_Bound", "Investigate",
        ch$Evidence,
        "Verify source table to rule out misaligned or copy-pasted CI bounds across interventions."
      )
    }
  }

  # 7. Very low CE probability (<= 10%) paired with low ICER (< 50,000) - e.g., Paper 436
  if (has_cols(c("Cost_Effectiveness_Value", "CE_Probability", "Final_Result_Text"))) {
    hit_prob <- !is.na(tb$Cost_Effectiveness_Value) &
      tb$Cost_Effectiveness_Value > 0 & tb$Cost_Effectiveness_Value < 50000 &
      !is.na(tb$CE_Probability) & tb$CE_Probability <= 0.10
    if (any(hit_prob)) {
      d <- tb[hit_prob, , drop = FALSE]
      add_flag(
        d, "Low_Prob_With_Low_ICER", "Investigate",
        paste0("ICER: ", d$Cost_Effectiveness_Value, " | Prob: ", d$CE_Probability,
               " | ", substr(d$Final_Result_Text, 1, 80)),
        "Confirm in source PDF whether probability reflects a wide/dominated tail or a transcription typo."
      )
    }
  }

  # 8. Multi-arm expansion exceeding numbered CE_Code_Raw entries (INTL)
  if (has_cols(c("Paper_id", ".summary_row_id", "CE_Code_Raw"))) {
    grp_cols <- intersect(c("Paper_id", ".summary_row_id", "Perspective"), names(tb))
    exp_tb <- tb |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols))) |>
      dplyr::summarise(
        Author_Year = dplyr::first(dplyr::coalesce(.data$Author_Year, NA_character_)),
        n_rows = dplyr::n(),
        raw_str = dplyr::first(dplyr::coalesce(.data$CE_Code_Raw, "")),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        max_code = vapply(.data$raw_str, function(s) {
          m <- stringr::str_extract_all(s, "\\((\\d+)\\)")[[1]]
          if (length(m) == 0L) NA_integer_ else max(as.integer(gsub("[^0-9]", "", m)))
        }, integer(1))
      ) |>
      dplyr::filter(!is.na(.data$max_code), .data$n_rows > .data$max_code)
    if (nrow(exp_tb) > 0L) {
      add_flag(
        exp_tb, "Expansion_Exceeds_CE_Codes", "Defect",
        paste0("Rows: ", exp_tb$n_rows, " vs max code (", exp_tb$max_code, ") | ",
               gsub("[\\r\\n]+", " / ", exp_tb$raw_str, perl = TRUE)),
        "Verify arm alignment so extra expanded rows do not inherit the wrong CE code."
      )
    }
  }

  # 9. Australia summary sheet checks (drag-fill years, stale out-of-scope tags, missing N_int)
  if (!is.null(aus_class_tb) && is.data.frame(aus_class_tb)) {
    pid_col <- intersect(c("paper_id", "Paper_id"), names(aus_class_tb))[1]
    ay_col  <- intersect(c("Lead author, Year", "Author_Year"), names(aus_class_tb))[1]
    pf_col  <- intersect(c("PF category"), names(aus_class_tb))[1]
    ni_col  <- grep("^No\\. of interventions", names(aus_class_tb), value = TRUE)[1]

    if (!is.na(pid_col) && !is.na(ay_col)) {
      yr_tb <- aus_class_tb |>
        dplyr::transmute(
          Paper_id    = as.character(.data[[pid_col]]),
          Author_Year = as.character(.data[[ay_col]])
        ) |>
        dplyr::group_by(.data$Paper_id) |>
        dplyr::summarise(
          n_yr = dplyr::n_distinct(.data$Author_Year),
          yrs  = paste(unique(.data$Author_Year), collapse = "; "),
          .groups = "drop"
        ) |>
        dplyr::filter(.data$n_yr > 1L)
      if (nrow(yr_tb) > 0L) {
        add_flag(
          yr_tb, "Author_Year_DragFill_Bug", "Defect",
          paste0("Multiple years for same paper_id: ", yr_tb$yrs),
          "Restore uniform publication year per paper_id (Excel drag-fill increment detected).",
          source_1L_chr = "aus_classifications_tb"
        )
      }
    }

    if (!is.na(pf_col)) {
      oos <- grepl("out of scope", dplyr::coalesce(aus_class_tb[[pf_col]], ""), ignore.case = TRUE)
      if (any(oos)) {
        d <- tibble::tibble(
          Paper_id    = as.character(aus_class_tb[[pid_col]][oos]),
          Author_Year = if (!is.na(ay_col)) as.character(aus_class_tb[[ay_col]][oos]) else NA_character_,
          pf          = aus_class_tb[[pf_col]][oos]
        )
        add_flag(
          d, "Stale_Out_Of_Scope_Label", "Policy_Sensitive",
          paste0("PF category: [", d$pf, "]"),
          "Update label if intervention (e.g., neuromodulation / rTMS) is confirmed in-scope.",
          source_1L_chr = "aus_classifications_tb"
        )
      }
    }

    if (!is.na(ni_col)) {
      na_n <- is.na(aus_class_tb[[ni_col]])
      if (any(na_n)) {
        d <- tibble::tibble(
          Paper_id    = as.character(aus_class_tb[[pid_col]][na_n]),
          Author_Year = if (!is.na(ay_col)) as.character(aus_class_tb[[ay_col]][na_n]) else NA_character_
        )
        add_flag(
          d, "Missing_Intervention_Count", "Defect",
          "No. of interventions column is NA",
          "Populate intervention count excluding comparators.",
          source_1L_chr = "aus_classifications_tb"
        )
      }
    }
  }

  # 10. Active-vs-text sanity on NA/non-ICER rows (informational only, never contradiction)
  if ("CE_Classification" %in% names(tb)) {
    na_rows <- tb[is.na(tb$CE_Classification), , drop = FALSE]
    if (nrow(na_rows) > 0L) {
      add_flag(
        na_rows, "Non_ICER_Or_Unclassified_Row", "Info",
        paste0("Outcome: [", dplyr::coalesce(na_rows$Outcome_Measure, "NA"), "] | Text: ",
               substr(dplyr::coalesce(na_rows$Final_Result_Text, ""), 1, 90)),
        "Expected for ROI / non-inferiority rows; verify manual classification in write-up."
      )
    }
  }

  # 11. Numeric values in Cost_Effectiveness_Value with missing Outcome_Measure (INMB/NMB/CCA/cost saving)
  if (has_cols(c("Paper_id", "Outcome_Measure", "Cost_Effectiveness_Value", "Final_Result_Text"))) {
    val_num <- suppressWarnings(as.numeric(tb$Cost_Effectiveness_Value))
    out_missing <- is.na(tb$Outcome_Measure) | trimws(as.character(tb$Outcome_Measure)) == ""
    txt_chr <- dplyr::coalesce(as.character(tb$Final_Result_Text), "")

    seed_hit <- out_missing & !is.na(val_num) & (
      abs(val_num) >= 1e6 |
        val_num < 0 |
        grepl("\\b(i?nmb|net monetary|cost[- ]saving|roi)\\b", txt_chr, ignore.case = TRUE)
    )

    # Expand to non-NA-classified sibling rows sharing Paper_id + Perspective + Final_Comparator
    # (catches 504 Passive: $141 alongside 504 Active: -$206 without duplicating 636/660 ROI rows)
    sib_cols <- intersect(c("Paper_id", "Perspective", "Final_Comparator"), names(tb))
    row_key <- do.call(paste, c(lapply(sib_cols, function(k) dplyr::coalesce(as.character(tb[[k]]), "")), sep = "||"))
    seed_keys <- unique(row_key[seed_hit])
    cls_ok <- if ("CE_Classification" %in% names(tb)) !is.na(tb$CE_Classification) else rep(TRUE, nrow(tb))
    hit_non_icer <- seed_hit | (out_missing & !is.na(val_num) & cls_ok & row_key %in% seed_keys)

    if (any(hit_non_icer)) {
      d <- tb[hit_non_icer, , drop = FALSE]
      add_flag(
        d, "Non_ICER_Value_In_CE_Column", "Info",
        paste0("Value: ", d$Cost_Effectiveness_Value, " | Text: ",
               substr(dplyr::coalesce(as.character(d$Final_Result_Text), ""), 1, 80)),
        "Verify statistic type (INMB / NMB / cost-consequence / cost saving) so it is not read or swept as an ICER."
      )
    }
  }

  # 12. Unresolved "?" codes in aus_classifications_tb (flags 549 rows 17, 20 [excluded prev], and 21)
  if (!is.null(aus_class_tb) && is.data.frame(aus_class_tb) && "Cost-effective" %in% names(aus_class_tb)) {
    pid_col <- intersect(c("paper_id", "Paper_id"), names(aus_class_tb))[1]
    ay_col  <- intersect(c("Lead author, Year", "Author_Year"), names(aus_class_tb))[1]
    int_col <- intersect(c("Intervention description"), names(aus_class_tb))[1]
    q_hit <- trimws(dplyr::coalesce(as.character(aus_class_tb[["Cost-effective"]]), "")) == "?"
    if (any(q_hit)) {
      d <- tibble::tibble(
        Paper_id    = if (!is.na(pid_col)) as.character(aus_class_tb[[pid_col]][q_hit]) else NA_character_,
        Author_Year = if (!is.na(ay_col)) as.character(aus_class_tb[[ay_col]][q_hit]) else NA_character_,
        desc        = if (!is.na(int_col)) substr(dplyr::coalesce(as.character(aus_class_tb[[int_col]][q_hit]), ""), 1, 60) else ""
      )
      add_flag(
        d, "Unresolved_Reviewer_Code", "Investigate",
        paste0("Cost-effective = '?' | ", d$desc),
        "Resolve '?' or confirm intervention is excluded (e.g., prevention per study protocol).",
        source_1L_chr = "aus_classifications_tb"
      )
    }
  }

  if (length(flags_ls) == 0L) {
    return(tibble::tibble(
      Issue_ID = character(), Cohort = character(), Source = character(),
      Paper_id = character(), Author_Year = character(), Rule_Name = character(),
      Severity = character(), Evidence_Text = character(), Suggested_Check = character()
    ))
  }
  # 13. Unnumbered study-level CE_Code_Raw bleeding onto Dominated / high-ICER rows (5426, 6022, 6357)
  if (has_cols(c("Paper_id", "CE_Code_Raw", "CE_Code_Reviewer", "Cost_Effectiveness_Status"))) {
    raw_clean <- trimws(dplyr::coalesce(as.character(tb$CE_Code_Raw), ""))
    unnumbered <- grepl("^(ce|not\\s*ce|marginally\\s*ce|uncertain)$", raw_clean, ignore.case = TRUE)
    val_num <- suppressWarnings(as.numeric(tb$Cost_Effectiveness_Value))
    txt_chr <- dplyr::coalesce(as.character(tb$Final_Result_Text), "")
    is_wta <- grepl("per\\s*(qaly|daly)\\s*(lost|loss)\\b", txt_chr, ignore.case = TRUE)
    bleed_hit <- unnumbered &
      tb$CE_Code_Reviewer == "CE" &
      (tb$Cost_Effectiveness_Status == "Dominated" |
         (!is.na(val_num) & val_num > 150000 & !is_wta))
    if (any(bleed_hit)) {
      d <- tb[bleed_hit, , drop = FALSE]
      add_flag(
        d, "Study_Level_Code_Bleed", "Defect",
        paste0("Raw=[", d$CE_Code_Raw, "] Rev=[", d$CE_Code_Reviewer,
               "] Status=[", d$Cost_Effectiveness_Status, "] Val=[",
               d$Cost_Effectiveness_Value, "] | ", substr(d$Final_Result_Text, 1, 70)),
        "Replace single study-level CE code with per-comparison (1), (2), ... codes in ALL_DE_QA_Intl.xlsx."
      )
    }
  }

  # 14. Outcome_Measure dropped even though Final_Result_Text names QALY or DALY (catches 5477)
  if (has_cols(c("Outcome_Measure", "Final_Result_Text"))) {
    out_na <- is.na(tb$Outcome_Measure) | trimws(as.character(tb$Outcome_Measure)) == ""
    names_util <- grepl("per\\s*(qaly|daly)\\b", dplyr::coalesce(tb$Final_Result_Text, ""), ignore.case = TRUE)
    hit_out <- out_na & names_util
    if (any(hit_out)) {
      d <- tb[hit_out, , drop = FALSE]
      add_flag(
        d, "Outcome_NA_With_Explicit_Unit", "Defect",
        paste0("Outcome=[NA] | ", substr(d$Final_Result_Text, 1, 100)),
        "Fix Outcome_Measure extraction regex so QALY/DALY denominator is preserved before classification."
      )
    }
  }
  dplyr::bind_rows(flags_ls) |>
    dplyr::mutate(Issue_ID = paste0(substr(cohort_1L_chr, 1, 3), "_", sprintf("%03d", dplyr::row_number()))) |>
    dplyr::select("Issue_ID", "Cohort", "Source", "Paper_id", "Author_Year",
                  "Rule_Name", "Severity", "Evidence_Text", "Suggested_Check")
}

#' Build Evidence Advisory Group Menu Bundle
#'
#' Assembles intervention menus, nomination distributions, and effectiveness summaries for EAG review.
#'
#' @param ingested_ls Named list of ingested EAG workbook sheets and metadata.
#' @param pooled_analysis_ls Named list returned by `make_pooled_ce_analysis_ls()`.
#' @param exclude_med_neuro_1L_lgl Logical scalar; whether to exclude medical/neurological non-mental-health entries.
#'
#' @return Named list of EAG menu and distribution tables.
#' @export
make_eag_menu_bundle_ls <- function(ingested_ls, pooled_analysis_ls, exclude_med_neuro_1L_lgl = TRUE) {
  paths_ls           <- ingested_ls[["paths_ls"]]
  source_hq_tb       <- pooled_analysis_ls[["high_quality"]][["pooled_coded_tb"]]
  source_hq_clean_tb <- transform_to_clean_menu_tb(source_hq_tb)
  source_hq_desc_tb  <- add_intervention_descriptions_tb(
    source_hq_clean_tb,
    aus_ic_tb  = ingested_ls[["aus_classifications_tb"]],
    intl_ic_tb = ingested_ls[["int_classifications_tb"]]
  )

  col_map_ls <- list(
    pf_cat       = get_first_col_chr(source_hq_desc_tb, c("Class_PF_Category", "PF_Category")),
    intv_type    = get_first_col_chr(source_hq_desc_tb, c("Class_SPT_Code", "Sub_Category")),
    intervention = get_first_col_chr(source_hq_desc_tb, c("Intervention_Description_Code", "Final_Intervention")),
    intv_desc    = "Intervention_Description_Clean",
    disorder     = get_first_col_chr(source_hq_desc_tb, c("Class_Disorder_Code", "Disorder", "Diagnosis")),
    severity     = get_first_col_chr(source_hq_desc_tb, c("Class_Severity_Code", "Severity")),
    population   = get_first_col_chr(source_hq_desc_tb, c("Class_Pop_Age_Code", "Population age code", "Class_Population", "Population")),
    nominated    = get_first_col_chr(source_hq_desc_tb, c("Nominated", "EAG_Nominated", "Nominated_Status"))
  )

  eag_menu_tb <- make_intervention_menu_tb(source_hq_desc_tb, col_map_ls, expand_pf_tokens_1L_lgl = TRUE) %>%
    transform_to_harmonized_ce_menu_tb() %>%
    add_effectiveness_to_menu_tb(ingested_ls[["effectiveness_tb"]]) %>%
    add_nominations_to_menu_tb(ingested_ls[["nominations_tb"]], exclude_med_neuro_1L_lgl = exclude_med_neuro_1L_lgl)

  # Build codebook AFTER nominations so nomination-only codes are captured
  active_codebook_tb <- make_active_menu_codebook_tb(
    menu_tb           = eag_menu_tb,
    source_hq_desc_tb = source_hq_desc_tb,
    col_map_ls        = col_map_ls,
    codebook_1L_chr   = paths_ls[["codebook_1L"]]
  )

  out_dir_1L  <- paths_ls[["pooled_out_dir_1L"]]
  ref_docx_1L <- file.path(out_dir_1L, "eag_landscape_ref.docx")
  make_landscape_ref_docx(ref_docx_1L)

  summary_counts_ls <- list(
    unique_aus_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_aus_total"),  sum(eag_menu_tb[["Aus_Total"]])),
    unique_intl_n = dplyr::coalesce(attr(eag_menu_tb, "unique_intl_total"), sum(eag_menu_tb[["Intl_Total"]])),
    unique_eff_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_eff_total"),  sum(eag_menu_tb[["Eff_Total"]])),
    unique_nom_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_nom_total"),  0L)
  )

  list(
    menu_tb           = eag_menu_tb,
    codebook_tb       = active_codebook_tb,
    col_map_ls        = col_map_ls,
    summary_counts_ls = summary_counts_ls,
    report_date_1L    = format(Sys.Date(), "%d %B %Y"),
    ref_docx_1L       = ref_docx_1L
  )
}

#' Make policy-controlled EAG Intervention Menu bundle from locked cohorts
#'
#' @export
make_eag_menu_policy_bundle_ls <- function(
    ingested_ls,
    aus_cohort_ls,
    intl_cohort_ls,
    out_dir_1L_chr,
    persp_priority_chr            = c("Societal", "Healthcare", "Payer"),
    grain_1L_chr                  = c("paper_interv", "paper_comp", "priority", "all"),
    verdict_source_1L_chr         = c("reviewer", "algorithm"),
    algo_verdict_col_1L_chr       = c("CE_Algo_Fixed", "CE_Classification_Algo"),
    conflict_policy_1L_chr        = c("keep", "exclude_active"),
    conflict_timing_1L_chr        = c("after_collapse", "before_collapse"),
    marginal_ce_policy_1L_chr     = c("strict", "compatible"),
    menu_marginal_bucket_1L_chr   = c("ce", "uncertain"),
    exclude_med_only_arm_1L_lgl   = TRUE,
    exclude_med_neuro_1L_lgl      = TRUE,
    drop_excluded_pf_cats_1L_lgl  = TRUE,
    use_parent_chapters_1L_lgl    = FALSE,
    parent_map_tb                 = make_pf_parent_map_tb()
) {
  grain_1L_chr                <- match.arg(grain_1L_chr)
  verdict_source_1L_chr       <- match.arg(verdict_source_1L_chr)
  algo_verdict_col_1L_chr     <- match.arg(algo_verdict_col_1L_chr)
  conflict_policy_1L_chr      <- match.arg(conflict_policy_1L_chr)
  conflict_timing_1L_chr      <- match.arg(conflict_timing_1L_chr)
  marginal_ce_policy_1L_chr   <- match.arg(marginal_ce_policy_1L_chr)
  menu_marginal_bucket_1L_chr <- match.arg(menu_marginal_bucket_1L_chr)

  dir.create(out_dir_1L_chr, recursive = TRUE, showWarnings = FALSE)
  ing_use <- ingested_ls
  ing_use[["paths_ls"]][["pooled_out_dir_1L"]] <- out_dir_1L_chr

  # 1. Per-cohort grain, perspective, and conflict policy
  aus_sel_ls <- make_cohort_policy_selection_ls(
    tb                          = aus_cohort_ls[["classified_tb"]],
    cohort_label_1L_chr         = "Australia",
    gt_high_not_ce_1L_lgl       = FALSE,
    persp_priority_chr          = persp_priority_chr,
    grain_1L_chr                = grain_1L_chr,
    conflict_policy_1L_chr      = conflict_policy_1L_chr,
    conflict_timing_1L_chr      = conflict_timing_1L_chr,
    algo_verdict_col_1L_chr     = algo_verdict_col_1L_chr,
    marginal_ce_policy_1L_chr   = marginal_ce_policy_1L_chr,
    exclude_med_only_arm_1L_lgl = exclude_med_only_arm_1L_lgl
  )
  intl_sel_ls <- make_cohort_policy_selection_ls(
    tb                          = intl_cohort_ls[["classified_tb"]],
    cohort_label_1L_chr         = "International",
    gt_high_not_ce_1L_lgl       = TRUE,
    persp_priority_chr          = persp_priority_chr,
    grain_1L_chr                = grain_1L_chr,
    conflict_policy_1L_chr      = conflict_policy_1L_chr,
    conflict_timing_1L_chr      = conflict_timing_1L_chr,
    algo_verdict_col_1L_chr     = algo_verdict_col_1L_chr,
    marginal_ce_policy_1L_chr   = marginal_ce_policy_1L_chr,
    exclude_med_only_arm_1L_lgl = exclude_med_only_arm_1L_lgl
  )

  # 2. Apply verdict_source and menu_marginal_bucket (keeping original reviewer column)
  update_verdict_col_tb <- function(df) {
    v_chr <- if (identical(verdict_source_1L_chr, "algorithm")) {
      as.character(df[["CE_Algo_Verdict_Used"]])
    } else {
      as.character(df[["CE_Classification_Reviewer"]])
    }
    if (identical(menu_marginal_bucket_1L_chr, "uncertain")) {
      v_chr <- ifelse(!is.na(v_chr) & stringr::str_squish(v_chr) == "Marginally CE", "Uncertain", v_chr)
    }
    dplyr::mutate(df, CE_Classification = v_chr)
  }

  aus_c_ls                    <- aus_cohort_ls
  aus_c_ls[["classified_tb"]] <- update_verdict_col_tb(aus_sel_ls[["selected_tb"]])
  intl_c_ls                    <- intl_cohort_ls
  intl_c_ls[["classified_tb"]] <- update_verdict_col_tb(intl_sel_ls[["selected_tb"]])

  # 3. Reuse make_pooled_ce_analysis_ls() with update_to_filter_intl() in pass-through mode
  pooled_analysis_ls <- make_pooled_ce_analysis_ls(
    ingested_ls           = ing_use,
    cohort_ce_ls          = list(aus = aus_c_ls, intl = intl_c_ls),
    export_outputs_1L_lgl = FALSE,
    intl_dedup_ls         = list(
      normalize_perspective_1L_lgl = FALSE,
      perspective_priority_chr     = NULL,
      outcome_priority_chr         = NULL,
      suppress_unknown_ce_1L_lgl   = FALSE,
      dedup_group_cols_chr         = NULL,
      unknown_group_cols_chr       = NULL
    )
  )

  source_hq_tb  <- pooled_analysis_ls[["high_quality"]][["pooled_coded_tb"]]
  expected_hq_n <- aus_sel_ls[["counts_ls"]][["n_final_hq"]] + intl_sel_ls[["counts_ls"]][["n_final_hq"]]
  stopifnot(nrow(source_hq_tb) == expected_hq_n)

  # 4. Build integrated menu with PF normalization & out-of-scope drops before joins
  source_hq_clean_tb <- transform_to_clean_menu_tb(source_hq_tb)
  source_hq_desc_tb  <- add_intervention_descriptions_tb(
    source_hq_clean_tb,
    aus_ic_tb  = ing_use[["aus_classifications_tb"]],
    intl_ic_tb = ing_use[["int_classifications_tb"]]
  )

  col_map_ls <- list(
    pf_cat       = get_first_col_chr(source_hq_desc_tb, c("Class_PF_Category", "PF_Category")),
    intv_type    = get_first_col_chr(source_hq_desc_tb, c("Class_SPT_Code", "Sub_Category")),
    intervention = get_first_col_chr(source_hq_desc_tb, c("Intervention_Description_Code", "Final_Intervention")),
    intv_desc    = "Intervention_Description_Clean",
    disorder     = get_first_col_chr(source_hq_desc_tb, c("Class_Disorder_Code", "Disorder", "Diagnosis")),
    severity     = get_first_col_chr(source_hq_desc_tb, c("Class_Severity_Code", "Severity")),
    population   = get_first_col_chr(source_hq_desc_tb, c("Class_Pop_Age_Code", "Population age code", "Class_Population", "Population")),
    nominated    = get_first_col_chr(source_hq_desc_tb, c("Nominated", "EAG_Nominated", "Nominated_Status"))
  )

  ce_menu_raw_tb  <- make_intervention_menu_tb(source_hq_desc_tb, col_map_ls, expand_pf_tokens_1L_lgl = TRUE)
  ce_menu_norm_tb <- ce_menu_raw_tb %>%
    add_pf_parent_hierarchy_tb(
      parent_map_tb        = parent_map_tb,
      drop_excluded_1L_lgl = drop_excluded_pf_cats_1L_lgl
    ) %>%
    update_menu_attrs_tb(ce_menu_raw_tb) %>%
    transform_to_harmonized_ce_menu_tb()

  menu_eff_tb <- add_effectiveness_to_menu_tb(ce_menu_norm_tb, ing_use[["effectiveness_tb"]])
  menu_nom_tb <- add_nominations_to_menu_tb(
    menu_eff_tb,
    ing_use[["nominations_tb"]],
    exclude_med_neuro_1L_lgl = exclude_med_neuro_1L_lgl
  )

  # Re-apply hierarchy after nominations so nomination-only out-of-scope / casing variants match
  excl_ce_chr <- attr(ce_menu_norm_tb, "excluded_pf_cats", exact = TRUE)
  eag_menu_tb <- menu_nom_tb %>%
    add_pf_parent_hierarchy_tb(
      parent_map_tb        = parent_map_tb,
      drop_excluded_1L_lgl = drop_excluded_pf_cats_1L_lgl
    )
  excl_nom_chr <- attr(eag_menu_tb, "excluded_pf_cats", exact = TRUE)
  eag_menu_tb  <- update_menu_attrs_tb(eag_menu_tb, menu_nom_tb)
  parent_summary_tb <- make_parent_chapter_summary_tb(
    source_hq_tb         = source_hq_desc_tb,
    pf_col_1L_chr        = col_map_ls[["pf_cat"]],
    parent_map_tb        = parent_map_tb,
    drop_excluded_1L_lgl = drop_excluded_pf_cats_1L_lgl
  )

  attr(eag_menu_tb, "use_parent_chapters") <- isTRUE(use_parent_chapters_1L_lgl)
  attr(eag_menu_tb, "parent_summary_tb")   <- parent_summary_tb
  active_codebook_tb <- make_active_menu_codebook_tb(
    menu_tb           = eag_menu_tb,
    source_hq_desc_tb = source_hq_desc_tb,
    col_map_ls        = col_map_ls,
    codebook_1L_chr   = ing_use[["paths_ls"]][["codebook_1L"]]
  )

  ref_docx_1L <- file.path(out_dir_1L_chr, "eag_landscape_ref.docx")
  make_landscape_ref_docx(ref_docx_1L)

  summary_counts_ls <- list(
    unique_aus_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_aus_total"),  sum(eag_menu_tb[["Aus_Total"]], na.rm = TRUE)),
    unique_intl_n = dplyr::coalesce(attr(eag_menu_tb, "unique_intl_total"), sum(eag_menu_tb[["Intl_Total"]], na.rm = TRUE)),
    unique_eff_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_eff_total"),  sum(eag_menu_tb[["Eff_Total"]], na.rm = TRUE)),
    unique_nom_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_nom_total"),  0L)
  )

  audit_cols_chr <- intersect(
    c("Cohort", "Paper_id", "Author_Year", "Final_Intervention", "Final_Comparator",
      "Perspective", "Quality", "CE_Classification_Reviewer", "CE_Algo_Verdict_Used",
      "CE_Algo_Allowable_Used", "CE_Review_Status", "Conflict_Type", "Active_Conflict_lgl"),
    names(aus_sel_ls[["audit_tb"]])
  )

  list(
    menu_tb             = eag_menu_tb,
    codebook_tb         = active_codebook_tb,
    col_map_ls          = col_map_ls,
    summary_counts_ls   = summary_counts_ls,
    report_date_1L      = format(Sys.Date(), "%d %B %Y"),
    ref_docx_1L         = ref_docx_1L,
    use_parent_chapters = isTRUE(use_parent_chapters_1L_lgl),
    parent_summary_tb = parent_summary_tb,
    policy_ls           = list(
      persp_priority_chr           = persp_priority_chr,
      grain_1L_chr                 = grain_1L_chr,
      verdict_source_1L_chr        = verdict_source_1L_chr,
      algo_verdict_col_1L_chr      = algo_verdict_col_1L_chr,
      conflict_policy_1L_chr       = conflict_policy_1L_chr,
      conflict_timing_1L_chr       = conflict_timing_1L_chr,
      marginal_ce_policy_1L_chr    = marginal_ce_policy_1L_chr,
      menu_marginal_bucket_1L_chr  = menu_marginal_bucket_1L_chr,
      exclude_med_only_arm_1L_lgl  = exclude_med_only_arm_1L_lgl,
      exclude_med_neuro_1L_lgl     = exclude_med_neuro_1L_lgl,
      drop_excluded_pf_cats_1L_lgl = drop_excluded_pf_cats_1L_lgl,
      excluded_pf_cats_chr         = sort(unique(c(excl_ce_chr, excl_nom_chr))),
      cohort_counts_tb             = dplyr::bind_rows(
        tibble::as_tibble(aus_sel_ls[["counts_ls"]]),
        tibble::as_tibble(intl_sel_ls[["counts_ls"]])
      )
    ),
    conflict_audit_tb   = dplyr::bind_rows(
      dplyr::select(aus_sel_ls[["audit_tb"]], dplyr::all_of(audit_cols_chr)),
      dplyr::select(intl_sel_ls[["audit_tb"]], dplyr::all_of(audit_cols_chr))
    ),
    conflict_dropped_tb = dplyr::bind_rows(
      dplyr::select(aus_sel_ls[["dropped_tb"]], dplyr::all_of(audit_cols_chr)),
      dplyr::select(intl_sel_ls[["dropped_tb"]], dplyr::all_of(audit_cols_chr))
    )
  )
}



#' Build EAG Pipeline File Paths Configuration
#'
#' Constructs and validates standard input, output, function, and R Markdown template paths for the EAG workflow.
#'
#' @param path_to_input_1L_chr Scalar directory path to input workbooks.
#' @param path_to_output_1L_chr Scalar directory path for generated outputs.
#' @param functions_path_1L_chr Scalar file path to the directory containing pipeline R function scripts.
#' @param rmd_template_1L_chr Scalar file path to the R Markdown report template.
#'
#' @return Named list of resolved directory and file paths.
#' @export
make_eag_pipeline_paths_ls <- function(path_to_input_1L_chr,
                                       path_to_output_1L_chr,
                                       functions_path_1L_chr = "R/functions.R",
                                       rmd_template_1L_chr   = NULL) {
  rds_dir_1L <- file.path(path_to_output_1L_chr, "RDS_Bundles")
  list(
    input_dir_1L          = path_to_input_1L_chr,
    output_dir_1L         = path_to_output_1L_chr,
    rds_dir_1L            = rds_dir_1L,
    functions_path_1L     = functions_path_1L_chr,
    rmd_template_1L       = rmd_template_1L_chr,
    macro_cache_1L        = file.path(path_to_input_1L_chr, "Processing", "macro_index_2024_snapshot.rds"),
    ce_workbook_1L        = file.path(path_to_input_1L_chr, "Cost_Effectiveness", "CostEffectiveness_FINAL.xlsx"),
    intl_summary_1L       = file.path(path_to_input_1L_chr, "Cost_Effectiveness", "ALL_DE_QA_Intl.xlsx"),
    intl_ext_dir_1L       = file.path(path_to_input_1L_chr, "Cost_Effectiveness", "Original data extraction"),
    effectiveness_1L      = file.path(path_to_input_1L_chr, "Effectiveness", "Effectiveness_Evidence_FINAL.xlsx"),
    nominations_1L        = file.path(path_to_input_1L_chr, "Nominations", "Survey_2_FINAL_CL.xlsx"),
    codebook_1L           = file.path(path_to_input_1L_chr, "Note_and_Codes_FINAL.xlsx"),
    qa_overrides_37_1L    = file.path(path_to_input_1L_chr, "Processing", "qa_overrides_37papers.csv"),
    aus_out_dir_1L        = file.path(path_to_output_1L_chr, "Aus_37"),
    intl_out_dir_1L       = file.path(path_to_output_1L_chr, "Intl_471"),
    pooled_out_dir_1L     = file.path(path_to_output_1L_chr, "Pooled_Aus_Intl"),
    rds_01_ingest_1L      = file.path(rds_dir_1L, "01_ingested_inputs_ls.rds"),
    rds_02_cohorts_1L     = file.path(rds_dir_1L, "02_cohort_ce_ls.rds"),
    rds_03_pooled_1L      = file.path(rds_dir_1L, "03_pooled_ce_analysis_ls.rds"),
    rds_04_menu_1L        = file.path(rds_dir_1L, "04_eag_menu_bundle_ls.rds")
  )
}


#' Split a classified cohort tibble using per-comparison EE-type exclusivity
#' @param tb Classified cohort tibble.
#' @param ... Arguments forwarded to `add_ee_type_cols()`.
#' @return Named list with `kept_tb`, `dropped_tb`, and `tagged_tb`.
#' @export
make_ee_type_filter_ls <- function(tb, ...) {
  tagged_tb <- add_ee_type_cols(tb, ...)
  list(
    kept_tb    = dplyr::filter(tagged_tb, .data$.keep_ee_lgl)  |> dplyr::select(-".keep_ee_lgl"),
    dropped_tb = dplyr::filter(tagged_tb, !.data$.keep_ee_lgl) |> dplyr::select(-".keep_ee_lgl"),
    tagged_tb  = tagged_tb
  )
}

#' Build Effectiveness Distribution Summary Table
#'
#' Summarises intervention effectiveness counts across target Prevention First categories.
#'
#' @param eff_tb Tibble of effectiveness evaluation records.
#' @param target_pf_cats_chr Character vector of target Prevention First (PF) category labels.
#' @param expand_pf_tokens_1L_lgl Logical scalar; whether multi-valued PF category tokens should be split into individual rows.
#'
#' @return Tibble of effectiveness counts and percentages by PF category.
#' @export
make_effectiveness_dist_tb <- function(eff_tb,
                                       target_pf_cats_chr = character(),
                                       expand_pf_tokens_1L_lgl = TRUE) {
  feature_cols_chr <- c(
    "Delivery modality"      = get_first_col_chr(eff_tb, c("Format A - delivery modality", "Format_A_delivery_modality", "Delivery modality")),
    "Delivery arrangement"   = get_first_col_chr(eff_tb, c("Format B - delivery arrangement", "Format_B_delivery_arrangement", "Delivery arrangement")),
    "Intervention deliverer" = get_first_col_chr(eff_tb, c("Intervention deliverer", "Intervention_deliverer", "Deliverer")),
    "Population (other)"     = get_first_col_chr(eff_tb, c("Population other code", "Population_other_code", "Population other"))
  )
  valid_feature_cols_chr <- feature_cols_chr[!is.na(feature_cols_chr)]

  work_tb <- eff_tb %>%
    dplyr::mutate(
      .row_id           = dplyr::row_number(),
      PF_Category       = transform_to_clean_code_str(.data[["PF category"]], "Other"),
      Intervention_Type = transform_to_clean_code_str(.data[["SPT code"]], "General / Unspecified", domain_1L = "spt"),
      Disorder          = transform_to_clean_code_str(.data[["Disorder code"]], "Unspecified", domain_1L = "disorder"),
      Severity          = transform_to_clean_code_str(.data[["Severity code"]], "Unspecified", domain_1L = "severity"),
      Population        = transform_to_clean_code_str(.data[["Population age code"]], "Unspecified"),
      Population        = dplyr::if_else(stringr::str_to_lower(.data[["Population"]]) == "unspecified", "Unspecified", stringr::str_to_upper(.data[["Population"]])),
      .eff_raw          = stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(as.character(.data[["Effective"]]), "uncertain"))),
      .eff_bucket       = dplyr::case_when(
        stringr::str_detect(.data[[".eff_raw"]], "^yes\\b|^effective\\b|positive") ~ "Yes",
        stringr::str_detect(.data[[".eff_raw"]], "^no\\b|not effective|ineffective|negative") ~ "No",
        TRUE ~ "Uncertain"
      ),
      .desc_val         = if ("Intervention description" %in% names(eff_tb)) {
        stringr::str_replace_all(as.character(.data[["Intervention description"]]), "[\\r\\n\\t]+", " ") %>%
          stringr::str_squish()
      } else {
        NA_character_
      },
      .source_val       = if ("Source of evidence" %in% names(eff_tb)) {
        stringr::str_squish(as.character(.data[["Source of evidence"]]))
      } else {
        NA_character_
      }
    )

  if (isTRUE(expand_pf_tokens_1L_lgl)) {
    work_tb <- work_tb %>%
      tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], target_pf_cats_chr = target_pf_cats_chr)
      ) %>%
      dplyr::distinct(.data[[".row_id"]], .data[["PF_Category"]], .keep_all = TRUE)
  } else {
    work_tb <- work_tb %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], target_pf_cats_chr = target_pf_cats_chr)
      )
  }

  grp_vars_chr  <- c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")
  pick_cols_chr <- c(".eff_bucket", unname(valid_feature_cols_chr))

  work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Eff_Total          = dplyr::n(),
      Eff_Yes_N          = sum(.data[[".eff_bucket"]] == "Yes"),
      Eff_No_N           = sum(.data[[".eff_bucket"]] == "No"),
      Eff_Unc_N          = sum(.data[[".eff_bucket"]] == "Uncertain"),
      Eff_Yes_Str        = make_formatted_n_pct(.data[["Eff_Yes_N"]], .data[["Eff_Total"]]),
      Eff_No_Str         = make_formatted_n_pct(.data[["Eff_No_N"]],  .data[["Eff_Total"]]),
      Eff_Unc_Str        = make_formatted_n_pct(.data[["Eff_Unc_N"]], .data[["Eff_Total"]]),
      Effective_Overall  = dplyr::case_when(
        .data[["Eff_Yes_N"]] == .data[["Eff_Total"]] ~ "Yes",
        .data[["Eff_No_N"]]  == .data[["Eff_Total"]] ~ "No",
        .data[["Eff_Unc_N"]] == .data[["Eff_Total"]] ~ "Uncertain",
        TRUE                                         ~ "Varies by feature"
      ),
      Variation_Features = get_varying_features(
        dplyr::pick(dplyr::all_of(pick_cols_chr)),
        valid_feature_cols_chr
      ),
      Evidence_Sources   = make_summary_of_extra_col(.data[[".source_val"]]),
      Eff_Interventions  = make_summary_of_extra_col(.data[[".desc_val"]], sep_1L = " || "),
      .groups            = "drop"
    )
}

#' Build the 17-Column Effectiveness Evidence Flextable for One PF Concept
#'
#' @param sub_tb Tibble filtered to one `PF_Category`.
#' @param font_1L Font family (default `"Arial Narrow"`).
#' @param font_size_dbl Body font size in pt (default `6`).
#' @param header_bg_1L Header background hex colour (default `"#00384E"`).
#' @param target_width_dbl Total table width in inches (default `10.72`).
#' @return A styled `flextable`, or `NULL` if `sub_tb` has zero rows.
#' @export
make_eff_evidence_ft <- function(
    sub_tb,
    font_1L          = "Arial Narrow",
    font_size_dbl    = 6,
    header_bg_1L     = "#00384E",
    target_width_dbl = 10.72
) {
  if (is.null(sub_tb) || nrow(sub_tb) == 0L) return(NULL)

  ord_tb <- sub_tb %>%
    dplyr::mutate(.has_author = nzchar(.data[["Lead_Author_Year"]])) %>%
    dplyr::arrange(
      dplyr::desc(.data[[".has_author"]]),
      stringr::str_to_lower(.data[["Lead_Author_Year"]]),
      stringr::str_to_lower(.data[["Source_Of_Evidence"]]),
      stringr::str_to_lower(.data[["Disorder_Code"]]),
      stringr::str_to_lower(.data[["SPT_Code"]])
    )

  disp_tb <- tibble::tibble(
    `Lead author, Year`                  = ord_tb[["Lead_Author_Year"]],
    `Source of evidence`                 = ord_tb[["Source_Of_Evidence"]],
    `Intervention description`           = ord_tb[["Intervention_Desc"]],
    `SPT code`                           = ord_tb[["SPT_Code"]],
    `Number of studies`                  = ord_tb[["Number_Of_Studies"]],
    `Australian studies`                 = ord_tb[["Australian_Studies"]],
    `Setting / Context`                  = ord_tb[["Setting_Context"]],
    `Format A - delivery modality`       = ord_tb[["Format_A"]],
    `Format B - delivery arrangement`    = ord_tb[["Format_B"]],
    `Population age code`                = ord_tb[["Pop_Age_Code"]],
    `Population other code`              = ord_tb[["Pop_Other_Code"]],
    `Severity code`                      = ord_tb[["Severity_Code"]],
    `Disorder code`                      = ord_tb[["Disorder_Code"]],
    `Intervention deliverer`             = ord_tb[["Deliverer"]],
    `Key findings`                       = ord_tb[["Key_Findings"]],
    `Effective?`                         = ord_tb[["Effective"]],
    `Quality of evidence`                = ord_tb[["Quality_Of_Evidence"]]
  )
  names(disp_tb)[names(disp_tb) == "Format A - delivery modality"]    <- "Format A \u2013 delivery modality"
  names(disp_tb)[names(disp_tb) == "Format B - delivery arrangement"] <- "Format B \u2013 delivery arrangement"
  # Base widths sum to 10.72 in; scaled to match target_width_dbl
  base_w_dbl <- c(
    0.78, 0.62, 1.50, 0.39, 0.40, 0.39, 0.62, 0.51, 0.51,
    0.41, 0.41, 0.36, 0.40, 0.56, 1.88, 0.42, 0.56
  )
  col_w_dbl <- base_w_dbl * (target_width_dbl / sum(base_w_dbl))

  bdr_thin <- officer::fp_border(color = "#CBD5E1", width = 0.5)
  bdr_hdr  <- officer::fp_border(color = header_bg_1L, width = 0.75)

  eff_low <- stringr::str_to_lower(stringr::str_squish(disp_tb[["Effective?"]]))
  yes_i   <- which(eff_low == "yes")
  no_i    <- which(eff_low == "no")
  unc_i   <- which(grepl("uncertain", eff_low))

  ft <- flextable::flextable(disp_tb) %>%
    flextable::font(fontname = font_1L, part = "all") %>%
    flextable::fontsize(size = font_size_dbl, part = "body") %>%
    flextable::fontsize(size = max(font_size_dbl, 6), part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::color(color = "#FFFFFF", part = "header") %>%
    flextable::bg(bg = header_bg_1L, part = "header") %>%
    flextable::border_remove() %>%
    flextable::hline(border = bdr_thin, part = "body") %>%
    flextable::vline(border = bdr_thin, part = "body") %>%
    flextable::hline_top(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "body") %>%
    flextable::padding(padding.top = 2, padding.bottom = 2, padding.left = 2, padding.right = 2, part = "body") %>%
    flextable::padding(padding.top = 3, padding.bottom = 3, padding.left = 2, padding.right = 2, part = "header") %>%
    flextable::valign(valign = "top", part = "body") %>%
    flextable::valign(valign = "center", part = "header") %>%
    flextable::align(align = "left", part = "all") %>%
    flextable::align(j = c(4L, 5L, 6L, 10L, 11L, 12L, 13L, 16L), align = "center", part = "all") %>%
    flextable::width(width = col_w_dbl) %>%
    flextable::set_table_properties(layout = "fixed")

  if (length(yes_i) > 0L) {
    ft <- ft %>%
      flextable::bg(i = yes_i, j = 16L, bg = "#DCFCE7", part = "body") %>%
      flextable::color(i = yes_i, j = 16L, color = "#166534", part = "body")
  }
  if (length(no_i) > 0L) {
    ft <- ft %>%
      flextable::bg(i = no_i, j = 16L, bg = "#FEE2E2", part = "body") %>%
      flextable::color(i = no_i, j = 16L, color = "#991B1B", part = "body")
  }
  if (length(unc_i) > 0L) {
    ft <- ft %>%
      flextable::bg(i = unc_i, j = 16L, bg = "#FEF3C7", part = "body") %>%
      flextable::color(i = unc_i, j = 16L, color = "#92400E", part = "body")
  }

  ft
}

#' Emit Compact Code Definitions Beneath an Effectiveness Table
#' @export
write_eff_code_legend_md <- function(sub_tb, codebook_tb) {
  if (is.null(codebook_tb) || !is.data.frame(codebook_tb) || nrow(codebook_tb) == 0L) return(invisible(NULL))

  domain_map_ls <- list(
    "Intervention Type" = "SPT_Code",
    "Population"        = "Pop_Age_Code",
    "Severity"          = "Severity_Code",
    "Disorder"          = "Disorder_Code"
  )
  skip_tok_chr <- c("", "NA", "NS", "NO", "OTHER", "MIXED", "UNCLEAR", "GENERAL", "ALL")

  parts_chr <- character(0)
  for (dom_1L in names(domain_map_ls)) {
    col_1L <- domain_map_ls[[dom_1L]]
    if (!(col_1L %in% names(sub_tb))) next
    toks_chr <- unlist(stringr::str_split(dplyr::coalesce(as.character(sub_tb[[col_1L]]), ""), "\\s*[,;|/]\\s*"))
    toks_chr <- sort(unique(stringr::str_squish(toks_chr)))
    toks_chr <- toks_chr[!(stringr::str_to_upper(toks_chr) %in% skip_tok_chr)]
    if (length(toks_chr) == 0L) next

    cb_sub <- codebook_tb %>%
      dplyr::filter(
        .data[["Domain"]] == dom_1L,
        stringr::str_to_upper(stringr::str_squish(.data[["Code"]])) %in% stringr::str_to_upper(toks_chr),
        !grepl("Definition not found", .data[["Label"]], ignore.case = TRUE)
      ) %>%
      dplyr::distinct(.data[["Code"]], .data[["Label"]]) %>%
      dplyr::arrange(.data[["Code"]])

    if (nrow(cb_sub) > 0L) {
      defs_1L <- paste0(cb_sub[["Code"]], " = ", cb_sub[["Label"]], collapse = "; ")
      parts_chr <- c(parts_chr, paste0("**", dom_1L, ":** ", defs_1L))
    }
  }

  if (length(parts_chr) > 0L) {
    cat(sprintf("\n\n*Codes — %s.*\n\n", paste(parts_chr, collapse = " | ")))
  }
  invisible(NULL)
}

#' Make landscape reference docx inheriting styles from an existing Word document
#'
#' @param target_docx_1L Path to the existing Word report (never modified).
#' @param ref_out_1L Output path for the cloned landscape reference `.docx`.
#' @param landscape_1L_lgl Logical; `TRUE` keeps A4 landscape (`11.69 x 8.27 in`)
#'   for `10.72 in` menu tables; `FALSE` preserves target doc orientation.
#' @return Path `ref_out_1L`.
#' @export
make_embed_ref_docx <- function(
    target_docx_1L,
    ref_out_1L,
    landscape_1L_lgl = TRUE
) {
  stopifnot(file.exists(target_docx_1L))
  doc <- officer::read_docx(path = target_docx_1L)
  print(doc, target = ref_out_1L)
  update_docx_page_orientation(
    docx_path_1L     = ref_out_1L,
    landscape_1L_lgl = landscape_1L_lgl
  )
  ref_out_1L
}

#' Build Export Catalogue Table
#'
#' Formats classified cost-effectiveness evaluations with rich intervention labels and clean metadata columns for export.
#'
#' @param classified_tb Tibble of cost-effectiveness evaluations containing `CE_Classification` and metadata columns.
#'
#' @return Tibble formatted for catalogue export and HTML rendering.
#' @export
make_export_catalogue_tb <- function(classified_tb) {
  rich_inter_chr <- dplyr::coalesce(
    dplyr::na_if(stringr::str_squish(get_vec_typed(classified_tb, "Class_Intervention_Desc", "character")), ""),
    get_vec_typed(classified_tb, "Final_Intervention", "character")
  )

  classified_tb %>%
    dplyr::mutate(
      Intervention_Rich = rich_inter_chr,
      Intervention      = rich_inter_chr
    )
}

#' Build Extracted Versus Source Comparison Table
#'
#' Creates a side-by-side audit table comparing extracted Stage 2 bounds against raw Extended and Summary source text.
#'
#' @param master_ci_tb Tibble of master evaluations augmented with matched cost/outcome bounds and QA flags.
#' @param extended_tb Tibble representing the raw or validated Extended extraction sheet.
#' @param summary_tb Tibble representing the Summary extraction sheet or a cohort summary table.
#'
#' @return Tibble for visual verification of extracted cost and outcome bounds.
#' @export
make_extracted_vs_source_tb <- function(
    master_ci_tb,
    extended_tb = NULL,
    summary_tb = NULL
) {
  fmt_val_ci <- function(pt_num, st_chr, lo_num, hi_num, lo_st, hi_st, digits = 2L) {
    pt_str <- dplyr::case_when(
      !is.na(st_chr) & !(st_chr %in% c("Numeric", "")) ~ as.character(st_chr),
      !is.na(pt_num) ~ formatC(pt_num, format = "f", digits = digits, big.mark = ","),
      TRUE ~ "NA"
    )
    lo_str <- dplyr::case_when(
      !is.na(lo_st) & !(lo_st %in% c("Numeric", "")) ~ as.character(lo_st),
      !is.na(lo_num) ~ formatC(lo_num, format = "f", digits = digits, big.mark = ","),
      TRUE ~ "NA"
    )
    hi_str <- dplyr::case_when(
      !is.na(hi_st) & !(hi_st %in% c("Numeric", "")) ~ as.character(hi_st),
      !is.na(hi_num) ~ formatC(hi_num, format = "f", digits = digits, big.mark = ","),
      TRUE ~ "NA"
    )
    paste0(pt_str, " [", lo_str, ", ", hi_str, "]")
  }

  base_tb <- master_ci_tb %>%
    dplyr::mutate(
      .row_ord = dplyr::row_number(),
      Paper_id = as.character(.data$Paper_id),
      Context = paste(
        dplyr::coalesce(.data$Perspective, "NA"),
        dplyr::coalesce(.data$Time_Horizon, "NA"),
        dplyr::coalesce(.data$Outcome_Measure, "NA"),
        sep = " | "
      ),
      Comparison = paste(
        dplyr::coalesce(.data$Final_Intervention, "NA"),
        "vs",
        dplyr::coalesce(.data$Final_Comparator, "NA")
      )
    )

  cost_rows <- base_tb %>%
    dplyr::transmute(
      .row_ord = .data$.row_ord,
      Paper_id = .data$Paper_id,
      Context = .data$Context,
      Comparison = .data$Comparison,
      Metric = "1_Cost",
      Extracted = fmt_val_ci(
        .data$Incremental_Cost, NA_character_,
        .data$Cost_CI_Lower, .data$Cost_CI_Upper,
        .data$Cost_CI_Lower_Status, .data$Cost_CI_Upper_Status,
        digits = 2L
      ),
      Source_Text = .data$Matched_Cost_Ext_Text,
      Provenance = paste0(
        "Pt:", dplyr::coalesce(.data$Cost_Point_Source, "NA"),
        " | CI:", dplyr::coalesce(.data$Cost_CI_Source, "NA")
      ),
      Match_Confidence = dplyr::coalesce(.data$Cost_Match_Confidence, "Unmatched")
    )

  out_rows <- base_tb %>%
    dplyr::transmute(
      .row_ord = .data$.row_ord,
      Paper_id = .data$Paper_id,
      Context = .data$Context,
      Comparison = .data$Comparison,
      Metric = "2_Outcome",
      Extracted = fmt_val_ci(
        .data$Incremental_Outcome, NA_character_,
        .data$Outcome_CI_Lower, .data$Outcome_CI_Upper,
        .data$Outcome_CI_Lower_Status, .data$Outcome_CI_Upper_Status,
        digits = 3L
      ),
      Source_Text = .data$Matched_Outcome_Ext_Text,
      Provenance = paste0(
        "Pt:", dplyr::coalesce(.data$Outcome_Point_Source, "NA"),
        " | CI:", dplyr::coalesce(.data$Outcome_CI_Source, "NA")
      ),
      Match_Confidence = dplyr::coalesce(.data$Outcome_Match_Confidence, "Unmatched")
    )

  ce_source_vec <- dplyr::if_else(
    !is.na(base_tb$Matched_CE_Ext_Text),
    paste0("Master: ", dplyr::coalesce(base_tb$Final_Result_Text, "NA"), " || Ext: ", base_tb$Matched_CE_Ext_Text),
    as.character(base_tb$Final_Result_Text)
  )

  ce_rows <- base_tb %>%
    dplyr::transmute(
      .row_ord = .data$.row_ord,
      Paper_id = .data$Paper_id,
      Context = .data$Context,
      Comparison = .data$Comparison,
      Metric = "3_CE",
      Extracted = fmt_val_ci(
        .data$Cost_Effectiveness_Value, .data$Cost_Effectiveness_Status,
        .data$CE_CI_Lower, .data$CE_CI_Upper,
        .data$CE_CI_Lower_Status, .data$CE_CI_Upper_Status,
        digits = 2L
      ),
      Source_Text = ce_source_vec,
      Provenance = paste0(
        "Pt:", dplyr::coalesce(.data$CE_Point_Source, "Master_Original"),
        " | CI:", dplyr::coalesce(.data$CE_CI_Source, "NA")
      ),
      Match_Confidence = dplyr::coalesce(.data$CE_Match_Confidence, "Direct")
    )

  vis_tb <- dplyr::bind_rows(cost_rows, out_rows, ce_rows) %>%
    dplyr::arrange(.data$.row_ord, .data$Metric) %>%
    dplyr::select(-".row_ord")

  # Join 37 raw extended results (1 row per Paper_id)
  if (!is.null(extended_tb) && nrow(extended_tb) > 0L) {
    e_id_col <- intersect(c("Paper_id", "paper_id"), names(extended_tb))[1L]
    e_txt_col <- intersect(c("Results", "Result", "Text"), names(extended_tb))[1L]
    if (!is.na(e_id_col) && !is.na(e_txt_col)) {
      ext_lookup_tb <- extended_tb %>%
        dplyr::transmute(
          Paper_id = as.character(.data[[e_id_col]]),
          .raw_ext = stringr::str_squish(as.character(.data[[e_txt_col]]))
        ) %>%
        dplyr::filter(!is.na(.data$Paper_id), !is.na(.data$.raw_ext), nzchar(.data$.raw_ext)) %>%
        dplyr::group_by(.data$Paper_id) %>%
        dplyr::summarise(
          Raw_Extended_Text = paste(unique(.data$.raw_ext), collapse = "\n---\n"),
          .groups = "drop"
        )
      vis_tb <- dplyr::left_join(vis_tb, ext_lookup_tb, by = "Paper_id")
    }
  }

  # Join 43 raw summary CE results (collapsed per Paper_id to prevent row duplication)
  if (!is.null(summary_tb) && nrow(summary_tb) > 0L) {
    s_id_col <- intersect(c("Paper_id", "paper_id"), names(summary_tb))[1L]
    if (!is.na(s_id_col)) {
      s_ctx_cols <- intersect(c("Perspective", "Time_Horizon", "Outcome_Measure", "Final_Intervention", "Intervention"), names(summary_tb))
      s_txt_cols <- get_summary_ce_result_cols(summary_tb)
      if (length(s_txt_cols) == 0L) {
        s_txt_cols <- setdiff(
          names(summary_tb)[vapply(summary_tb, is.character, logical(1L))],
          c(s_id_col, s_ctx_cols)
        )
      }
      if (length(s_txt_cols) > 0L) {
        s_raw_vec <- apply(summary_tb[, s_txt_cols, drop = FALSE], 1L, function(r) {
          vals <- stringr::str_squish(as.character(r))
          vals <- vals[!is.na(vals) & nzchar(vals)]
          paste(unique(vals), collapse = " | ")
        })
        s_ctx_vec <- if (length(s_ctx_cols) > 0L) {
          apply(summary_tb[, s_ctx_cols, drop = FALSE], 1L, function(r) {
            vals <- stringr::str_squish(as.character(r))
            vals <- vals[!is.na(vals) & nzchar(vals)]
            if (length(vals) == 0L) "" else paste0("[", paste(vals, collapse = " | "), "] ")
          })
        } else {
          rep("", nrow(summary_tb))
        }

        sum_lookup_tb <- tibble::tibble(
          Paper_id = as.character(summary_tb[[s_id_col]]),
          .ctx_tag = s_ctx_vec,
          .raw_sum = s_raw_vec
        ) %>%
          dplyr::filter(!is.na(.data$Paper_id), !is.na(.data$.raw_sum), nzchar(.data$.raw_sum)) %>%
          dplyr::group_by(.data$Paper_id) %>%
          dplyr::mutate(
            .entry = dplyr::if_else(
              dplyr::n() > 1L & nzchar(.data$.ctx_tag),
              paste0(.data$.ctx_tag, .data$.raw_sum),
              .data$.raw_sum
            )
          ) %>%
          dplyr::summarise(
            Raw_Summary_CE_Text = paste(unique(.data$.entry), collapse = "\n---\n"),
            .groups = "drop"
          )

        vis_tb <- dplyr::left_join(vis_tb, sum_lookup_tb, by = "Paper_id")
      }
    }
  }

  vis_tb
}

#' Run Stage 2 Cost and Outcome Extraction Pipeline
#'
#' Normalises uncertainty bounds, matches Extended cost/outcome candidates, resolves ties, and runs QA audits.
#'
#' @param master_tb Tibble of Stage 1 master cost-effectiveness evaluations.
#' @param extended_tb Tibble representing the raw or validated Extended extraction sheet.
#' @param summary_tb Tibble representing the Summary extraction sheet or a cohort summary table.
#' @param extraction_scope_chr Scalar character string indicating extraction scope (`"full"` or `"ce_only"`).
#' @param target_currency_chr Scalar three-letter ISO currency code for harmonised outputs (default `"AUD"`).
#' @param cost_priority_chr Scalar character string specifying cost selection priority (`"total_first"` or `"incremental_first"`).
#' @param backfill_point_estimates_lgl Logical scalar; whether missing numeric cost or outcome point estimates should be backfilled from matched Extended results.
#' @param tie_policy_chr Scalar character string specifying tie-breaking policy when multiple Extended candidates match equally (`"prefer_higher_score"` or `"flag_ambiguous"`).
#' @param overrides_tb Optional tibble of manual cost/outcome matching overrides.
#' @param ontology_ls Named list of Stage 2 extraction and QA ontology rules created by `make_he_extraction_ontology_ls()`.
#'
#' @return Named list containing `master_ci_tb`, `ext_cost_out_tb`, `qa_audit_tb`, and `visual_review_tb`.
#' @export
make_extraction_results_ls <- function(
    master_tb,
    extended_tb = NULL,
    summary_tb = NULL,
    extraction_scope_chr = c("full", "ce_only"),
    target_currency_chr = "AUD",
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
    overrides_tb = NULL,
    ontology_ls = make_he_extraction_ontology_ls(cost_priority_chr)
) {
  extraction_scope_chr <- match.arg(extraction_scope_chr)
  cost_priority_chr    <- match.arg(cost_priority_chr)
  tie_policy_chr       <- match.arg(tie_policy_chr)
  is_full              <- identical(extraction_scope_chr, "full")

  # Typed empty fallback guarantees downstream Stage 4 joins/filters never fail in ce_only mode
  empty_ext_tb <- tibble::tibble(
    Paper_id            = character(),
    Metric_Type         = character(),
    Ext_Source          = character(),
    Ext_Analysis_Type   = character(),
    Ext_Perspective     = character(),
    Ext_Time_Horizon    = character(),
    Ext_Intervention    = character(),
    Ext_Comparator      = character(),
    Ext_Outcome_Measure = character(),
    Cost_Subtype        = character(),
    CE_Subtype          = character(),
    Ext_Point_Estimate  = numeric(),
    Ext_Point_Status    = character(),
    Ext_CI_Lower        = numeric(),
    Ext_CI_Upper        = numeric(),
    Ext_CI_Lower_Status = character(),
    Ext_CI_Upper_Status = character(),
    Ext_Metric_Text     = character()
  )

  # 1. Master inline CE uncertainty extraction
  master_base_tb <- transform_master_uncertainty_bounds(master_tb)

  if (is_full) {
    master_base_tb <- transform_cost_outcome_uncertainty_bounds(master_base_tb)
  }

  # 2. Extract candidate blocks according to scope
  ext_cost_out_tb <- if (is_full && !is.null(extended_tb) && "Results" %in% names(extended_tb)) {
    get_cost_outcome_results_from_extended_tb(extended_tb, ontology_ls = ontology_ls)
  } else {
    empty_ext_tb
  }

  ext_ce_tb <- if (!is.null(extended_tb) || !is.null(summary_tb)) {
    get_ce_bounds_from_extended_tb(
      extended_tb = extended_tb,
      summary_tb  = summary_tb,
      ontology_ls = ontology_ls
    )
  } else {
    empty_ext_tb
  }

  ext_all_tb <- dplyr::bind_rows(ext_cost_out_tb, ext_ce_tb)

  # 3. Unified matching & guarded backfilling
  roles_chr <- if (is_full) c("outcome", "cost", "ce") else "ce"
  master_ci_tb <- transform_master_with_ext_cost_outcome_ci(
    master_tb                    = master_base_tb,
    ext_cost_outcome_tb          = ext_all_tb,
    backfill_point_estimates_lgl = backfill_point_estimates_lgl,
    cost_priority_chr            = cost_priority_chr,
    tie_policy_chr               = tie_policy_chr,
    target_currency_chr          = target_currency_chr,
    roles_chr                    = roles_chr,
    ontology_ls                  = ontology_ls
  )

  # 4. Apply Gate 2 QA overrides (automatically tags provenance as "QA_Override")
  if (!is.null(overrides_tb) && nrow(overrides_tb) > 0L) {
    master_ci_tb <- transform_with_he_qa_overrides(master_ci_tb, overrides_tb)
  }

  # 5. QA audit & unmatched audit
  qa_audit_tb <- make_he_qa_audit_tb(master_ci_tb, ontology_ls = ontology_ls)
  master_ci_tb$QA_Flags <- qa_audit_tb$QA_Flags

  non_empty_flags <- qa_audit_tb$QA_Flags[!is.na(qa_audit_tb$QA_Flags) & nzchar(qa_audit_tb$QA_Flags)]
  qa_summary_tb <- if (length(non_empty_flags) == 0L) {
    tibble::tibble(QA_Flags = character(), n = integer())
  } else {
    tibble::tibble(QA_Flags = unlist(stringr::str_split(non_empty_flags, ";\\s*"))) %>%
      dplyr::count(.data$QA_Flags, sort = TRUE)
  }

  unmatched_ext_tb <- if (is_full && nrow(ext_cost_out_tb) > 0L) {
    make_unmatched_ext_audit_tb(master_ci_tb, ext_cost_out_tb)
  } else {
    empty_ext_tb %>%
      dplyr::select(
        "Paper_id", "Metric_Type", "Ext_Perspective", "Ext_Time_Horizon",
        "Ext_Intervention", "Ext_Comparator", "Ext_Outcome_Measure",
        "Ext_Point_Estimate", "Ext_CI_Lower", "Ext_CI_Upper", "Ext_Metric_Text"
      )
  }

  # 6. Scope-aware KPIs (out-of-scope metrics marked NA rather than alarming 0%)
  kpi_tb <- tibble::tibble(
    Extraction_Scope       = extraction_scope_chr,
    Total_Rows             = nrow(master_ci_tb),
    Total_Papers           = dplyr::n_distinct(master_ci_tb$Paper_id),
    Cost_Point_Coverage    = if (is_full) round(100 * mean(!is.na(master_ci_tb$Incremental_Cost)), 1L) else NA_real_,
    Cost_CI_Coverage       = if (is_full) round(100 * mean(!is.na(master_ci_tb$Cost_CI_Lower_Status)), 1L) else NA_real_,
    Outcome_Point_Coverage = if (is_full) round(100 * mean(!is.na(master_ci_tb$Incremental_Outcome)), 1L) else NA_real_,
    Outcome_CI_Coverage    = if (is_full) round(100 * mean(!is.na(master_ci_tb$Outcome_CI_Lower_Status)), 1L) else NA_real_,
    CE_Point_Coverage      = round(100 * mean(!is.na(master_ci_tb$Cost_Effectiveness_Value) |
                                                dplyr::coalesce(master_ci_tb$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated", "Similar")), 1L),
    CE_CI_Coverage         = round(100 * mean(!is.na(master_ci_tb$CE_CI_Lower_Status)), 1L),
    CE_CI_Backfilled_N     = sum(dplyr::coalesce(master_ci_tb$CE_CI_Source, "") == "Extended_Backfill"),
    Flagged_Rows           = length(non_empty_flags),
    Unmatched_Ext_Items    = nrow(unmatched_ext_tb)
  )

  visual_review_tb <- if (!is.null(extended_tb)) {
    make_extracted_vs_source_tb(master_ci_tb, extended_tb, summary_tb)
  } else {
    NULL
  }

  list(
    master_ci_tb     = master_ci_tb,
    ext_cost_out_tb  = ext_cost_out_tb,
    ext_ce_tb        = ext_ce_tb,
    qa_audit_tb      = qa_audit_tb,
    qa_summary_tb    = qa_summary_tb,
    unmatched_ext_tb = unmatched_ext_tb,
    kpi_tb           = kpi_tb,
    visual_review_tb = visual_review_tb,
    ontology_ls      = ontology_ls
  )
}

#' Format Count and Percentage Strings
#'
#' Formats integer counts and denominators as `'n (xx.x%)'` strings.
#'
#' @param n_int Integer scalar or vector of counts.
#' @param denom_int Integer vector of denominators corresponding to `n_int`.
#'
#' @return Character vector of formatted count-and-percentage labels.
#' @export
make_formatted_n_pct <- function(n_int, denom_int) {
  dplyr::if_else(
    denom_int == 0L,
    "\u2014",
    sprintf("%d (%d%%)", n_int, as.integer(round(100 * n_int / denom_int)))
  )
}

#' Make Tab 8 Full Reference Dataset table
#' @param base_tb Reviewer base tibble.
#' @param prio_subset_lbl_1L_chr Optional display header for priority-perspective subset column.
#' @return Full reference tibble preserving `Record_Tier_Key` for 4-tier switching.
#' @export
make_full_reference_tb <- function(base_tb, prio_subset_lbl_1L_chr = NULL) {
  ord_tb <- dplyr::arrange(base_tb, .data[["Author_Year"]], .data[["Study_ID"]], .data[["Sheet_Row"]])
  out_tb <- dplyr::transmute(
    ord_tb,
    `Author / Year`                            = .data[["Author_Year"]],
    `Study ID`                                 = .data[["Study_ID"]],
    `Intervention`                             = .data[["Intervention"]],
    `Comparator`                               = .data[["Comparator"]],
    `Comparison (Intervention vs. Comparator)` = .data[["Comparison"]],
    `Perspective`                              = .data[["Perspective"]],
    `Time Horizon`                             = .data[["Time_Horizon"]],
    `Evaluation Type`                          = .data[["EE_Type"]],
    `Outcome / Metric`                         = .data[["Outcome_Metric"]],
    `Extracted Result`                         = .data[["Extracted_Result"]],
    `Reviewer Verdict`                         = .data[["Reviewer_Verdict"]],
    `Auto Verdict`                             = .data[["Auto_Verdict"]],
    `Review Status`                            = .data[["Review_Status"]],
    `Sheet Check`                              = .data[["Sheet_Check"]],
    `Primary (1/Interv)`                       = .data[["Interv_View_Lbl"]],
    `Primary (1/Comp)`                         = .data[["Primary_View_Lbl"]],
    `In Priority Set`                          = .data[["Priority_View_Lbl"]],
    `Tier-0 Selection Note`                    = .data[["Drop_Reason_Tier0"]],
    `Original Summary Cell`                    = .data[["Source_Extract"]],
    `Sheet Row`                                = .data[["Sheet_Row"]],
    Record_Tier_Key                            = .data[["Record_Tier_Key"]]
  )
  add_optional_prio_col_tb(out_tb, ord_tb, prio_subset_lbl_1L_chr)
}


#' Audit Primary Grain Duplicate Conflicts
#'
#' Identifies rows sharing identical `grain_cols_chr` keys that exhibit conflicting values.
#'
#' @param evaluation_unit_tb Tibble of candidate evaluation units prior to grain deduplication.
#' @param grain_cols_chr Character vector of column names defining the primary analytic comparison grain.
#'
#' @return Tibble of conflicting grain groups and diagnostic details.
#' @export
make_grain_conflict_audit <- function(
    evaluation_unit_tb,
    grain_cols_chr
) {
  evaluation_unit_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grain_cols_chr))) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::ungroup()
}

#' Build Grouped Cost-Effectiveness Summary Table
#'
#' Computes paper counts, comparison counts, and CE/Not-CE/Uncertain breakdowns grouped by `grp_cols_chr`.
#'
#' @param data_tb Tibble of cost-effectiveness comparisons to summarise or prepare.
#' @param grp_cols_chr Character vector of grouping column names for stratified summaries.
#'
#' @return Tibble of grouped cost-effectiveness summary counts.
#' @export
make_grouped_ce_summary_tb <- function(data_tb, grp_cols_chr) {
  work_tb <- data_tb %>%
    dplyr::mutate(
      PF_Category = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_PF_Category", "character")), ""),
        "Unspecified"
      ),
      Sub_Category = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_SPT_Code", "character")), ""),
        "None / NA"
      ),
      Intervention_Description_Code = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Intervention_Description_Code", "character")), ""),
        "Unspecified"
      ),
      .ce_class = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "CE_Classification", "character")), ""),
        "Uncertain"
      ),
      .cost_lo = get_vec_typed(., "Cost_CI_Lower", "numeric"),
      .cost_hi = get_vec_typed(., "Cost_CI_Upper", "numeric"),
      .out_lo  = get_vec_typed(., "Outcome_CI_Lower", "numeric"),
      .out_hi  = get_vec_typed(., "Outcome_CI_Upper", "numeric"),
      .cost_saving_lgl = !is.na(.data$.cost_lo) & !is.na(.data$.cost_hi) & (.data$.cost_lo < 0) & (.data$.cost_hi < 0),
      .cost_inc_lgl    = !is.na(.data$.cost_lo) & !is.na(.data$.cost_hi) & (.data$.cost_lo > 0) & (.data$.cost_hi > 0),
      .cost_unc_lgl    = !.data$.cost_saving_lgl & !.data$.cost_inc_lgl,
      .out_pos_lgl     = !is.na(.data$.out_lo) & !is.na(.data$.out_hi) & (.data$.out_lo > 0) & (.data$.out_hi > 0),
      .out_neg_lgl     = !is.na(.data$.out_lo) & !is.na(.data$.out_hi) & (.data$.out_lo < 0) & (.data$.out_hi < 0),
      .out_unc_lgl     = !.data$.out_pos_lgl & !.data$.out_neg_lgl,
      .ce_unc_lgl      = stringr::str_detect(.data$.ce_class, stringr::regex("uncertain", ignore_case = TRUE)),
      .ce_yes_lgl      = !.data$.ce_unc_lgl & (stringr::str_detect(.data$.ce_class, "^CE(\\s|$|\\()") | (.data$.ce_class == "Marginally CE")),
      .ce_no_lgl       = !.data$.ce_unc_lgl & !.data$.ce_yes_lgl & stringr::str_detect(.data$.ce_class, "^Not CE")
    )

  work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols_chr))) %>%
    dplyr::summarise(
      Comparisons                    = dplyr::n(),
      Papers                         = dplyr::n_distinct(stats::na.omit(get_vec_typed(dplyr::pick(dplyr::everything()), "Paper_id", "character"))),
      `Cost saving`                  = sum(.data$.cost_saving_lgl, na.rm = TRUE),
      `Cost increasing`              = sum(.data$.cost_inc_lgl, na.rm = TRUE),
      `Uncertain cost impacts`       = sum(.data$.cost_unc_lgl, na.rm = TRUE),
      `Positive outcomes`            = sum(.data$.out_pos_lgl, na.rm = TRUE),
      `Negating outcomes`            = sum(.data$.out_neg_lgl, na.rm = TRUE),
      `Uncertain outcomes`           = sum(.data$.out_unc_lgl, na.rm = TRUE),
      `Cost-effective`               = sum(.data$.ce_yes_lgl, na.rm = TRUE),
      `Not cost-effective`           = sum(.data$.ce_no_lgl, na.rm = TRUE),
      `Uncertain cost-effectiveness` = sum(.data$.ce_unc_lgl, na.rm = TRUE),
      .groups                        = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(.data$Papers), dplyr::across(dplyr::all_of(grp_cols_chr)))
}

#' Build Stage 2 Extraction and QA Ontology
#'
#' Defines regex patterns, unit scales, perspective normalisers, and QA thresholds for Stage 2 extraction.
#'
#' @param cost_priority_chr Scalar character string specifying cost selection priority (`"total_first"` or `"incremental_first"`).
#'
#' @return Named list of Stage 2 ontology definitions.
#' @export
make_he_extraction_ontology_ls <- function(
    cost_priority_chr = c("total_first", "healthcare_first", "any")
) {
  cost_priority_chr <- match.arg(cost_priority_chr)

  list(
    cost_priority_chr = cost_priority_chr,

    currency_re_chr = "(?i)(?:AUD\\$|USD\\$|NZD\\$|CAD\\$|SGD\\$|HK\\$|A\\$|AU\\$|US\\$|NZ\\$|CA\\$|C\\$|S\\$|R\\$|\\bAUD\\b|\\bUSD\\b|\\bGBP\\b|\\bEUR\\b|\\bCAD\\b|\\bNZD\\b|\\bSGD\\b|\\bHKD\\b|\\bJPY\\b|\\bCNY\\b|\\bRMB\\b|\\bCHF\\b|\\bSEK\\b|\\bDKK\\b|\\bNOK\\b|\\bINR\\b|\\bZAR\\b|\\bBRL\\b|\\bMXN\\b|\\bKRW\\b|\\$|\u00a3|\u20ac|\u00a5|\u20b9|\u20a9)",

    # Require attached single-letter suffixes (62M) vs optional space for full words (18.2 million)
    multipliers_tb = tibble::tribble(
      ~pattern,                                      ~factor,
      "(?i)\\d(?:\\s*(?:billion|bn)|[b])\\b",         1e9,
      "(?i)\\d(?:\\s*(?:million|mn)|[m])\\b",         1e6,
      "(?i)\\d(?:\\s*(?:thousand)|[k])\\b",           1e3
    ),

    scale_multipliers = c(
      billion = 1e9, bn = 1e9, b = 1e9,
      million = 1e6, mn = 1e6, m = 1e6,
      thousand = 1e3, k = 1e3
    ),

    # Clinical scale names containing numbers so they are never mistaken for point estimates
    scale_names_re_chr = "(?i)\\b(?:K10|PHQ[- ]?9|GAD[- ]?7|EQ[- ]?5D(?:[- ]?[35]L)?|SF[- ]?(?:6D|12|36)|GHQ[- ]?12|AQoL[- ]?(?:4D|8D)|CHU[- ]?9D|HUI[- ]?[23]|BDI[- ]?(?:II|2))\\b",

    perspectives_tb = tibble::tribble(
      ~pattern,                                                                                       ~label,
      "societal",                                                                                     "Societal",
      "payer|third[- ]party|government|public\\s+sector|(?:department|ministry)\\s+of\\s+health|medicare|nhs|medicaid", "Payer",
      "(?:mental\\s+)?health[- ]?(?:sector|system|care)|healthcare|clinical|provider",                "Healthcare"
    ),

    outcome_measures_tb = tibble::tribble(
      ~pattern,                            ~label,
      "\\bqalys?\\b",                      "QALY",
      "\\bdalys?\\b",                      "DALY",
      "\\blygs?\\b|\\blife[- ]?years?\\b", "LYG",
      "\\bmadrs\\b",                       "MADRS",
      "\\bk10\\b",                         "K10",
      "\\bpsp\\b",                         "PSP",
      "\\bphq[- ]?9\\b",                   "PHQ9",
      "\\bgad[- ]?7\\b",                   "GAD7",
      "\\beq[- ]?5d(?:[- ]?[35]l)?\\b",    "EQ-5D",
      "\\bsf[- ]?36\\b",                   "SF-36",
      "\\bsf[- ]?12\\b",                   "SF-12",
      "\\bsf[- ]?6d\\b",                   "SF-6D",
      "\\bghq[- ]?12\\b",                  "GHQ-12",
      "\\bmde\\b",                         "MDE_DAY",
      "\\brelapses?\\b",                   "RELAPSE",
      "\\bremissions?\\b",                 "REMISSION",
      "\\brecover(?:y|ed)\\b",             "RECOVERY"
    ),

    cost_negation_re_chr = "(?i)\\b(?:cost\\s+savings?|net\\s+savings?|cost\\s+reduction|lower|less|cheaper)\\b",

    headers_ls = list(
      cost_re_chr    = "^(?:incremental\\s+(?:health\\s*care\\s+)?costs?|net\\s+costs?|cost\\s+savings?)\\b",
      outcome_re_chr = "^incremental\\s+(?:clinical\\s+)?(?:outcomes?|qalys?|dalys?|effectiveness|effects?|utility|utilities)\\b",
      ce_excl_re_chr = "(?i)\\b(icer|icur|cost[- ]effectiveness|cost[- ]utility|inmb|nmb|roi|bcr)\\b|(?:per|/)\\s*(qalys?|dalys?|points?|cases?|relapses?|remissions?|life[- ]?years?)\\b",
      ci_pref_re_chr = "(?i)(?:90%|95%|99%)?(?:\\s+[a-z-]+){0,3}?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*",
      hc_util_re_chr = "health\\s*care\\s*utili[sz]ation|healthcare\\s*utili[sz]ation|utili[sz]ation"
    ),

    valid_status_ls = list(
      cost    = c("Numeric", "Cost saving", "Cost increasing"),
      outcome = c("Numeric", "Superior", "Inferior"),
      ce      = c("Numeric", "Dominant", "Dominated", "Similar")
    )
  )
}

#' Build Input Sheet Schema Contract
#'
#' Specifies required and optional columns for Summary and Extended extraction sheets by extraction scope.
#'
#' @param extraction_scope_chr Scalar character string indicating extraction scope (`"full"` or `"ce_only"`).
#'
#' @return Named list defining the input schema contract.
#' @export
make_he_input_contract_ls <- function(
    extraction_scope_chr = c("full", "ce_only")
) {
  extraction_scope_chr <- match.arg(extraction_scope_chr)
  req_ext_results <- identical(extraction_scope_chr, "full")

  list(
    extended = tibble::tribble(
      ~canonical,               ~required,       ~aliases,
      "Paper_id",               TRUE,            c("Paper_id", "paper_id", "PAPER_ID", "Study_ID"),
      "Results",                req_ext_results, c("Results", "Result", "Text", "Results_Text"),
      "Author_Year",            TRUE,            c("Author_Year", "Citation", "Study_Label", "Author"),
      "Country",                TRUE,            c("Country", "Study_Country", "Setting_Country"),
      "Year_of_Pricing",        FALSE,           c("Year_of_Pricing", "Price_Year", "Costing_Year", "Year of pricing & Discounting"),
      "ICER_Text",              FALSE,           c("ICER_Text", "ICER/ROI/BCR", "ICER", "ICER_ROI_BCR", "Cost_Effectiveness"),
      "Population extract",     FALSE,           c("Population extract", "Population_Extract", "Population"),
      "Diagnosis",              FALSE,           c("Diagnosis", "Condition"),
      "Setting_Category",       FALSE,           c("Setting_Category", "Setting"),
      "Study design (Cleaned)", FALSE,           c("Study design (Cleaned)", "Study_Design", "Study design"),
      "Intervention_Category",  FALSE,           c("Intervention_Category", "Intervention Category")
    ),
    summary = tibble::tribble(
      ~canonical,                      ~required, ~aliases,
      "Paper_id",                      TRUE,      c("Paper_id", "paper_id", "PAPER_ID", "Study_ID"),
      "Year of pricing & Discounting", FALSE,     c("Year of pricing & Discounting", "Year_of_Pricing", "Price_Year"),
      "Quality",                       FALSE,     c("Quality", "Study_Quality"),
      "Raw_Sum_Costs_Col",             FALSE,     c("Costs", "Incremental Costs", "Cost_Results", "Costs_Text"),
      "Raw_Sum_Out_Col",               FALSE,     c("Outcomes", "Incremental Outcomes", "Outcome_Results", "Outcomes_Text")
    )
  )
}

#' Build Health-Economic Pipeline Configuration
#'
#' Creates a validated configuration list governing Stages 1-4 of the health-economic harmonisation pipeline.
#'
#' @param extraction_scope_chr Scalar character string indicating extraction scope (`"full"` or `"ce_only"`).
#' @param target_country_chr Scalar character name or ISO3 code of the target country (default `"Australia"`).
#' @param target_currency_chr Scalar three-letter ISO currency code for harmonised outputs (default `"AUD"`).
#' @param target_price_year_int Integer scalar target price year for inflation and PPP harmonisation (default `2024L`).
#' @param adjust_unconverted_ce_lgl Logical scalar; whether to apply macro PPP/CPI conversion to unconverted cost-effectiveness point estimates.
#' @param cost_priority_chr Scalar character string specifying cost selection priority (`"total_first"` or `"incremental_first"`).
#' @param tie_policy_chr Scalar character string specifying tie-breaking policy when multiple Extended candidates match equally (`"prefer_higher_score"` or `"flag_ambiguous"`).
#' @param ccemg_order_chr Scalar character string specifying CCEMG conversion order (`"inflate_then_ppp"` or `"ppp_then_inflate"`).
#' @param missing_recent_index_chr Scalar character policy for handling missing recent price indices (`"extrapolate_cagr"`, `"clamp_latest"`, or `"na"`).
#' @param macro_cache_dir_chr Optional scalar directory path for caching macroeconomic index files.
#' @param macro_cache_path_chr Optional scalar file path to the cached macroeconomic index `.rds` file.
#' @param refresh_macro_cache_lgl Logical scalar; whether to force a fresh download of World Bank and OECD macroeconomic indices.
#' @param grain_cols_chr Character vector of column names defining the primary analytic comparison grain.
#' @param ontology_ls Named list of Stage 2 extraction and QA ontology rules created by `make_he_extraction_ontology_ls()`.
#' @param stage1_ontology_ls Named list of Stage 1 parsing patterns and rules built by `make_stage1_ontology_ls()`.
#' @param passthrough_meta_cols_ls Optional named list of extra metadata columns to carry forward from Summary/Extended sheets.
#' @param ce_source_overrides_tb Optional tibble specifying manual Summary vs. Extended cost-effectiveness source overrides by `Paper_id`.
#' @param qa_overrides_tb Optional tibble of manual QA flag overrides keyed by `Paper_id` or grain.
#' @param study_meta_overrides_tb Optional tibble of manual study currency/year metadata overrides.
#' @param custom_health_overrides_tb Optional tibble of custom country-year health price index or PPP overrides.
#' @param custom_input_renames_ls Optional named list of column rename mappings applied to raw input sheets.
#'
#' @return Named list of pipeline configuration parameters.
#' @export
make_he_pipeline_config_ls <- function(
    extraction_scope_chr        = c("full", "ce_only"),
    target_country_chr          = "Australia",
    target_currency_chr         = "AUD",
    target_price_year_int       = 2024L,
    adjust_unconverted_ce_lgl   = FALSE,
    cost_priority_chr           = "total_first",
    tie_policy_chr              = "flag_and_leave_na",
    ccemg_order_chr             = "inflate_then_ppp",
    missing_recent_index_chr    = "extrapolate_cagr",
    macro_cache_dir_chr         = "data/cache",
    macro_cache_path_chr        = NULL,
    refresh_macro_cache_lgl     = FALSE,
    grain_cols_chr              = c(
      "Paper_id", "Final_Intervention", "Final_Comparator",
      "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type",
      "Final_Result_Text"
    ),
    ontology_ls                 = make_he_extraction_ontology_ls(cost_priority_chr),
    stage1_ontology_ls          = make_stage1_ontology_ls(),
    passthrough_meta_cols_ls    = list(
      summary  = c("Quality"),
      extended = c("Cost-effective", "Type_of_EE", "No. intervention evaluated")
    ),
    ce_source_overrides_tb      = NULL,
    qa_overrides_tb             = NULL,
    study_meta_overrides_tb     = NULL,
    custom_health_overrides_tb  = NULL,
    custom_input_renames_ls     = list()
) {
  extraction_scope_chr <- match.arg(extraction_scope_chr)

  if (is.null(macro_cache_path_chr)) {
    macro_cache_path_chr <- file.path(macro_cache_dir_chr, "macro_index_tb.rds")
  } else if (missing(macro_cache_dir_chr)) {
    macro_cache_dir_chr <- dirname(macro_cache_path_chr)
  }

  list(
    extraction_scope_chr       = extraction_scope_chr,
    target_country_chr         = target_country_chr,
    target_currency_chr        = target_currency_chr,
    target_price_year_int      = as.integer(target_price_year_int),
    adjust_unconverted_ce_lgl  = adjust_unconverted_ce_lgl,
    cost_priority_chr          = cost_priority_chr,
    tie_policy_chr             = tie_policy_chr,
    ccemg_order_chr            = ccemg_order_chr,
    missing_recent_index_chr   = missing_recent_index_chr,
    macro_cache_dir_chr        = macro_cache_dir_chr,
    macro_cache_path_chr       = macro_cache_path_chr,
    refresh_macro_cache_lgl    = refresh_macro_cache_lgl,
    grain_cols_chr             = grain_cols_chr,
    ontology_ls                = ontology_ls,
    stage1_ontology_ls         = stage1_ontology_ls,
    passthrough_meta_cols_ls   = passthrough_meta_cols_ls,
    ce_source_overrides_tb     = ce_source_overrides_tb,
    qa_overrides_tb            = qa_overrides_tb,
    study_meta_overrides_tb    = study_meta_overrides_tb,
    custom_health_overrides_tb = custom_health_overrides_tb,
    custom_input_renames_ls    = custom_input_renames_ls
  )
}

#' Run End-to-End Health-Economic Harmonisation Pipeline
#'
#' Executes Stages 1 through 4 (master assembly, extraction, PPP/CPI harmonisation, and visual QA output).
#'
#' @param raw_data_ls Named list of raw ingested input sheets (typically `summary` and `extended`).
#' @param assemble_master_fn Function used to assemble the Stage 1 master evaluation table from validated inputs and pipeline configuration.
#' @param config_ls Named pipeline configuration list created by `make_he_pipeline_config_ls()`.
#' @param stop_after_stage_chr Scalar character string indicating the final pipeline stage to run (`"all"`, `"stage1"`, `"stage2"`, `"stage3"`, or `"stage4"`).
#' @param macro_cache_dir_chr Optional scalar directory path for caching macroeconomic index files.
#' @param html_out_path_chr Optional scalar file path where the interactive HTML comparison report should be written.
#' @param open_browser_lgl Logical scalar; whether to open the generated HTML visual comparison file in a browser.
#'
#' @return Named list containing all intermediate and final pipeline tables and diagnostics.
#' @export
make_he_pipeline_results_ls <- function(
    raw_data_ls,
    assemble_master_fn,
    config_ls = make_he_pipeline_config_ls(),
    stop_after_stage_chr = c("stage5_export", "stage0_schema", "stage1_master", "stage2_extract", "stage3_pricing", "stage4_harmonise"),
    macro_cache_dir_chr = NULL,
    html_out_path_chr = NULL,
    open_browser_lgl = FALSE
) {
  stop_after_stage_chr <- match.arg(stop_after_stage_chr)
  is_full <- identical(config_ls$extraction_scope_chr, "full")
  res_ls  <- list(config_ls = config_ls, review_gates = list())

  # --- STAGE 0: Schema Validation & Input Standardization ---
  res_ls$schema_report_tb <- validate_input_schema(
    raw_data_ls          = raw_data_ls,
    extraction_scope_chr = config_ls$extraction_scope_chr,
    strict_lgl           = TRUE
  )
  res_ls$updated_inputs_ls <- update_input_data_ls(
    raw_data_ls       = raw_data_ls,
    schema_report_tb  = res_ls$schema_report_tb,
    custom_renames_ls = config_ls$custom_input_renames_ls
  )
  if (stop_after_stage_chr == "stage0_schema") return(res_ls)

  # --- STAGE 1: Master Table Assembly & Gate 1 Review ---
  s1_ls     <- assemble_master_fn(res_ls$updated_inputs_ls, config_ls)
  master_tb <- s1_ls$master_tb

  for (num_col in c("Incremental_Cost", "Incremental_Outcome", "Cost_Effectiveness_Value")) {
    if (!num_col %in% names(master_tb)) master_tb[[num_col]] <- NA_real_
  }
  for (chr_col in c("Incremental_Cost_Type", "Cost_Effectiveness_Status", "Quality")) {
    if (!chr_col %in% names(master_tb)) master_tb[[chr_col]] <- NA_character_
  }
  master_tb <- update_master_with_passthrough_meta(
    master_tb                = master_tb,
    updated_inputs_ls        = res_ls$updated_inputs_ls,
    passthrough_meta_cols_ls = config_ls$passthrough_meta_cols_ls
  )
  if (!is.null(s1_ls$ce_comparison_tb)) {
    master_tb <- transform_to_chosen_ce_source(
      master_tb           = master_tb,
      ce_comparison_tb    = s1_ls$ce_comparison_tb,
      default_source_chr  = "summary",
      source_overrides_tb = config_ls$ce_source_overrides_tb
    )
  }

  validation_tb <- validate_master_table(master_tb, config_ls$grain_cols_chr)
  if (!is.null(s1_ls$stage1_diag_ls$dropped_papers_tb) && nrow(s1_ls$stage1_diag_ls$dropped_papers_tb) > 0L) {
    warning(
      sprintf("Stage 1 dropped %d summary paper(s): %s. Inspect pipe_ls$review_gates$gate1_ontology_and_grain$stage1_diag_ls$dropped_papers_tb.",
              nrow(s1_ls$stage1_diag_ls$dropped_papers_tb),
              paste(s1_ls$stage1_diag_ls$dropped_papers_tb$Paper_id, collapse = ", ")),
      call. = FALSE
    )
  }
  res_ls$stage1_ls <- list(
    master_tb        = master_tb,
    validation_tb    = validation_tb,
    grain_audit_tb   = make_grain_conflict_audit(master_tb, config_ls$grain_cols_chr),
    ce_comparison_tb = s1_ls$ce_comparison_tb
  )
  res_ls$review_gates$gate1_ontology_and_grain <- list(
    validation_tb    = validation_tb,
    warning_queue_tb = make_warning_flagged_candidates_tb(master_tb, validation_tb, s1_ls$ce_comparison_tb),
    stage1_diag_ls   = s1_ls$stage1_diag_ls
  )
  if (stop_after_stage_chr == "stage1_master") return(res_ls)

  # --- STAGE 2: Extraction, Backfill & Gate 2 Review ---
  he_pipe_ls <- make_extraction_results_ls(
    master_tb                    = master_tb,
    extended_tb                  = res_ls$updated_inputs_ls$extended,
    summary_tb                   = res_ls$updated_inputs_ls$summary,
    extraction_scope_chr         = config_ls$extraction_scope_chr,
    target_currency_chr          = config_ls$target_currency_chr,
    cost_priority_chr            = config_ls$cost_priority_chr,
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr               = config_ls$tie_policy_chr,
    overrides_tb                 = config_ls$qa_overrides_tb,
    ontology_ls                  = config_ls$ontology_ls
  )

  res_ls$stage2_ls <- he_pipe_ls
  res_ls$review_gates$gate2_extraction_qa <- list(
    qa_summary_tb    = he_pipe_ls$qa_summary_tb,
    flagged_audit_tb = dplyr::filter(he_pipe_ls$qa_audit_tb, !is.na(.data$QA_Flags)),
    unmatched_ext_tb = he_pipe_ls$unmatched_ext_tb
  )
  if (stop_after_stage_chr == "stage2_extract") return(res_ls)

  # --- STAGE 3: Study Pricing Metadata, Macro Indexing & Gate 3 Review ---
  study_meta_tb <- make_study_meta_tb(
    he_pipe_ls            = he_pipe_ls,
    raw_data_ls           = res_ls$updated_inputs_ls,
    manual_overrides_tb   = config_ls$study_meta_overrides_tb,
    target_price_year_int = config_ls$target_price_year_int
  )

  resolved_cache_dir <- macro_cache_dir_chr %||%
    config_ls$macro_cache_dir_chr %||%
    dirname(config_ls$macro_cache_path_chr %||% "data/cache/macro_index_tb.rds")

  resolved_cache_path <- if (!is.null(macro_cache_dir_chr)) {
    file.path(macro_cache_dir_chr, "macro_index_tb.rds")
  } else {
    config_ls$macro_cache_path_chr %||% file.path(resolved_cache_dir, "macro_index_tb.rds")
  }

  if (!dir.exists(resolved_cache_dir)) {
    dir.create(resolved_cache_dir, recursive = TRUE, showWarnings = FALSE)
  }

  macro_args_ls <- list(
    cache_path_chr             = resolved_cache_path,
    refresh_cache_lgl          = config_ls$refresh_macro_cache_lgl,
    custom_health_overrides_tb = config_ls$custom_health_overrides_tb
  )
  if ("cache_dir_chr" %in% names(formals(make_macro_index_tb))) {
    macro_args_ls$cache_dir_chr <- resolved_cache_dir
  }
  macro_index_tb <- do.call(make_macro_index_tb, macro_args_ls)

  paper_conversion_tb <- make_paper_conversion_tb(
    study_meta_tb            = study_meta_tb,
    macro_index_tb           = macro_index_tb,
    target_country_chr       = config_ls$target_country_chr,
    target_currency_chr      = config_ls$target_currency_chr,
    target_price_year_int    = config_ls$target_price_year_int,
    ccemg_order_chr          = config_ls$ccemg_order_chr,
    missing_recent_index_chr = config_ls$missing_recent_index_chr
  )

  res_ls$stage3_ls <- list(
    study_meta_tb       = study_meta_tb,
    macro_index_tb      = macro_index_tb,
    paper_conversion_tb = paper_conversion_tb
  )
  res_ls$review_gates$gate3_pricing_meta <- list(
    pricing_issues_tb = study_meta_tb %>%
      dplyr::filter(
        .data$Price_Year_Mismatch_Lgl |
          stringr::str_starts(.data$Price_Year_Source, "Fallback_|Missing") |
          .data$Currency_Source %in% c("Country_Default", "Missing")
      ),
    missing_factors_tb = paper_conversion_tb %>%
      dplyr::filter(is.na(.data$Health_Combined_Factor) | is.na(.data$General_Combined_Factor))
  )
  if (stop_after_stage_chr == "stage3_pricing") return(res_ls)

  res_ls$inflation_audit_ls <- make_inflation_audit_ls(he_pipe_ls)
  res_ls$stage4_ls <- make_ppp_cpi_harmonised_ls(
    he_pipe_ls                   = he_pipe_ls,
    paper_conversion_tb          = paper_conversion_tb,
    extraction_scope_chr         = config_ls$extraction_scope_chr,
    target_currency_chr          = config_ls$target_currency_chr,
    target_price_year_int        = config_ls$target_price_year_int,
    adjust_unconverted_costs_lgl = is_full,
    adjust_unconverted_ce_lgl    = isTRUE(config_ls$adjust_unconverted_ce_lgl),
    decompose_societal_lgl       = is_full
  )
  if (stop_after_stage_chr == "stage4_harmonise") return(res_ls)

  # --- STAGE 5: Visual QA Report & Export ---
  res_ls$visual_compare_tb <- make_visual_compare_tb(
    harm_ls           = res_ls$stage4_ls,
    study_meta_tb     = study_meta_tb,
    updated_inputs_ls = res_ls$updated_inputs_ls
  )

  if (!is.null(html_out_path_chr)) {
    res_ls$html_report_path_chr <- write_visual_compare_html(
      visual_compare_tb     = res_ls$visual_compare_tb,
      file_path_chr         = html_out_path_chr,
      target_currency_chr   = config_ls$target_currency_chr,
      target_price_year_int = config_ls$target_price_year_int,
      open_browser_lgl      = open_browser_lgl
    )
  }

  res_ls
}

#' Audit Stage 2 Extracted Bounds and Consistency
#'
#' Checks numeric bounds, point-in-CI bracketing, currency consistency, and plausibility across `master_ci_tb`.
#'
#' @param master_ci_tb Tibble of master evaluations augmented with matched cost/outcome bounds and QA flags.
#' @param ontology_ls Named list of Stage 2 extraction and QA ontology rules created by `make_he_extraction_ontology_ls()`.
#'
#' @return Tibble of row-level Stage 2 QA flags and audit diagnostics.
#' @export
make_he_qa_audit_tb <- function(
    master_ci_tb,
    ontology_ls = make_he_extraction_ontology_ls()
) {
  combine_flags_vec <- function(...) {
    cols_ls <- list(...)
    out_chr <- character(length(cols_ls[[1L]]))
    for (vals in cols_ls) {
      has_val <- !is.na(vals) & nzchar(vals)
      out_chr[has_val] <- ifelse(
        nzchar(out_chr[has_val]),
        paste(out_chr[has_val], vals[has_val], sep = "; "),
        vals[has_val]
      )
    }
    dplyr::na_if(out_chr, "")
  }

  n_rows <- nrow(master_ci_tb)
  get_num_col <- function(nm, fallback_nm = NULL) {
    if (nm %in% names(master_ci_tb)) suppressWarnings(as.numeric(master_ci_tb[[nm]]))
    else if (!is.null(fallback_nm) && fallback_nm %in% names(master_ci_tb)) suppressWarnings(as.numeric(master_ci_tb[[fallback_nm]]))
    else rep(NA_real_, n_rows)
  }
  get_chr_col <- function(nm) {
    if (nm %in% names(master_ci_tb)) dplyr::coalesce(master_ci_tb[[nm]], "") else rep("", n_rows)
  }

  orig_cost_num <- get_num_col("Master_Orig_Cost", "Incremental_Cost")
  orig_out_num  <- get_num_col("Master_Orig_Outcome", "Incremental_Outcome")
  orig_ce_num   <- get_num_col("Master_Orig_CE", "Cost_Effectiveness_Value")
  ext_cost_num  <- get_num_col("Ext_Matched_Cost")
  ext_out_num   <- get_num_col("Ext_Matched_Outcome")
  ext_ce_num    <- get_num_col("Ext_Matched_CE")

  cost_pt_src <- get_chr_col("Cost_Point_Source")
  out_pt_src  <- get_chr_col("Outcome_Point_Source")
  ce_pt_src   <- get_chr_col("CE_Point_Source")
  cost_conf   <- get_chr_col("Cost_Match_Confidence")
  out_conf    <- get_chr_col("Outcome_Match_Confidence")
  ce_conf     <- get_chr_col("CE_Match_Confidence")

  v_cost <- ontology_ls$valid_status_ls$cost
  v_out  <- ontology_ls$valid_status_ls$outcome
  v_ce   <- ontology_ls$valid_status_ls$ce

  master_ci_tb %>%
    dplyr::mutate(
      cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      out_num  = suppressWarnings(as.numeric(.data$Incremental_Outcome)),
      ce_num   = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),

      f_cost_asym = dplyr::if_else(xor(is.na(.data$Cost_CI_Lower_Status), is.na(.data$Cost_CI_Upper_Status)), "COST_ASYMMETRIC_BOUNDS", NA_character_),
      f_cost_inv  = dplyr::if_else(!is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) & (.data$Cost_CI_Lower > .data$Cost_CI_Upper), "COST_LOWER_GT_UPPER", NA_character_),
      f_cost_oob  = dplyr::if_else(!is.na(.data$cost_num) & ((!is.na(.data$Cost_CI_Lower) & .data$cost_num < (.data$Cost_CI_Lower - 1e-6)) | (!is.na(.data$Cost_CI_Upper) & .data$cost_num > (.data$Cost_CI_Upper + 1e-6))), "COST_POINT_OUTSIDE_CI", NA_character_),
      f_cost_disagree = dplyr::if_else(!is.na(orig_cost_num) & !is.na(ext_cost_num) & cost_pt_src != "QA_Override" & abs(orig_cost_num - ext_cost_num) > pmax(1, 0.02 * abs(orig_cost_num)), "COST_MASTER_EXT_DISAGREE", NA_character_),
      f_cost_tie  = dplyr::if_else(cost_conf == "Ambiguous_Tie", "COST_AMBIGUOUS_TIE", NA_character_),

      f_out_asym = dplyr::if_else(xor(is.na(.data$Outcome_CI_Lower_Status), is.na(.data$Outcome_CI_Upper_Status)), "OUTCOME_ASYMMETRIC_BOUNDS", NA_character_),
      f_out_inv  = dplyr::if_else(!is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) & (.data$Outcome_CI_Lower > .data$Outcome_CI_Upper), "OUTCOME_LOWER_GT_UPPER", NA_character_),
      f_out_oob  = dplyr::if_else(!is.na(.data$out_num) & ((!is.na(.data$Outcome_CI_Lower) & .data$out_num < (.data$Outcome_CI_Lower - 1e-6)) | (!is.na(.data$Outcome_CI_Upper) & .data$out_num > (.data$Outcome_CI_Upper + 1e-6))), "OUTCOME_POINT_OUTSIDE_CI", NA_character_),
      f_out_disagree = dplyr::if_else(!is.na(orig_out_num) & !is.na(ext_out_num) & out_pt_src != "QA_Override" & abs(orig_out_num - ext_out_num) > pmax(1e-3, 0.02 * abs(orig_out_num)), "OUTCOME_MASTER_EXT_DISAGREE", NA_character_),
      f_out_tie  = dplyr::if_else(out_conf == "Ambiguous_Tie", "OUTCOME_AMBIGUOUS_TIE", NA_character_),

      f_ce_asym = dplyr::if_else(xor(is.na(.data$CE_CI_Lower_Status), is.na(.data$CE_CI_Upper_Status)), "CE_ASYMMETRIC_BOUNDS", NA_character_),
      f_ce_inv  = dplyr::if_else(!is.na(.data$CE_CI_Lower) & !is.na(.data$CE_CI_Upper) & (.data$CE_CI_Lower > .data$CE_CI_Upper), "CE_LOWER_GT_UPPER", NA_character_),
      f_ce_oob  = dplyr::if_else(!is.na(.data$ce_num) & ((!is.na(.data$CE_CI_Lower) & .data$ce_num < (.data$CE_CI_Lower - 1e-6)) | (!is.na(.data$CE_CI_Upper) & .data$ce_num > (.data$CE_CI_Upper + 1e-6))), "CE_POINT_OUTSIDE_CI", NA_character_),
      f_ce_disagree = dplyr::if_else(!is.na(orig_ce_num) & !is.na(ext_ce_num) & ce_pt_src != "QA_Override" & abs(orig_ce_num - ext_ce_num) > pmax(1, 0.02 * abs(orig_ce_num)), "CE_MASTER_EXT_DISAGREE", NA_character_),
      f_ce_tie  = dplyr::if_else(ce_conf == "Ambiguous_Tie", "CE_AMBIGUOUS_TIE", NA_character_),

      f_vocab = dplyr::if_else(
        (!is.na(.data$Cost_CI_Lower_Status) & !(.data$Cost_CI_Lower_Status %in% v_cost)) |
          (!is.na(.data$Cost_CI_Upper_Status) & !(.data$Cost_CI_Upper_Status %in% v_cost)) |
          (!is.na(.data$Outcome_CI_Lower_Status) & !(.data$Outcome_CI_Lower_Status %in% v_out)) |
          (!is.na(.data$Outcome_CI_Upper_Status) & !(.data$Outcome_CI_Upper_Status %in% v_out)) |
          (!is.na(.data$CE_CI_Lower_Status) & !(.data$CE_CI_Lower_Status %in% v_ce)) |
          (!is.na(.data$CE_CI_Upper_Status) & !(.data$CE_CI_Upper_Status %in% v_ce)),
        "STATUS_VOCAB_VIOLATION", NA_character_
      ),

      QA_Flags = combine_flags_vec(
        .data$f_cost_asym, .data$f_cost_inv, .data$f_cost_oob, .data$f_cost_disagree, .data$f_cost_tie,
        .data$f_out_asym,  .data$f_out_inv,  .data$f_out_oob,  .data$f_out_disagree,  .data$f_out_tie,
        .data$f_ce_asym,   .data$f_ce_inv,   .data$f_ce_oob,   .data$f_ce_disagree,   .data$f_ce_tie,
        .data$f_vocab
      )
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "QA_Flags", "Perspective", "Time_Horizon", "Outcome_Measure",
      "Final_Intervention", "Final_Comparator",
      "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
      "Cost_CI_Lower", "Cost_CI_Upper", "Cost_Point_Source",
      "Cost_Match_Confidence", "Matched_Cost_Ext_Text",
      "Master_Orig_Outcome", "Ext_Matched_Outcome", "Incremental_Outcome",
      "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_Point_Source",
      "Outcome_Match_Confidence", "Matched_Outcome_Ext_Text",
      "Master_Orig_CE", "Ext_Matched_CE", "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
      "CE_CI_Lower", "CE_CI_Upper", "CE_CI_Lower_Status", "CE_CI_Upper_Status",
      "CE_CI_Source", "CE_Match_Confidence", "Matched_CE_Ext_Text", "Final_Result_Text"
    )))
}

#' Make dynamic column-header tooltip dictionary aligned with report parameters
#' @param t_low_1L Lower WTP threshold (default `64000`).
#' @param t_high_1L Upper WTP threshold (default `96000`).
#' @param prob_cut_1L Minimum CE probability cut-off (default `0.60`).
#' @param currency_sym_1L_chr Currency display symbol (default `"A$"`).
#' @param target_lbl_1L_chr Target price-year and currency label (default `"2024 AUD"`).
#' @param persp_order_lbl_1L_chr Active perspective priority order string.
#' @param default_tier_1L_chr Active opening tier (`"interv"`, `"primary"`, `"priority"`, `"all"`).
#' @param gt_high_not_ce_1L_lgl Logical; whether point estimates above `t_high_1L` force `Not CE`.
#' @param prio_subset_lbl_1L_chr Optional priority-perspective subset column label (`NULL` omits tooltip).
#' @param exclude_lbl_1L_chr Short noun phrase describing arms removed by `exclude_arm_fn`.
#' @param extra_tips_ls Optional named list of project-specific tooltip overrides or additions.
#' @return Named list mapping table column headers to plain-English hover tooltips.
#' @export
make_header_tips_ls <- function(t_low_1L               = 64000,
                                t_high_1L              = 96000,
                                prob_cut_1L            = 0.60,
                                currency_sym_1L_chr    = paste0("A", intToUtf8(36L)),
                                target_lbl_1L_chr      = "2024 AUD",
                                persp_order_lbl_1L_chr = "Societal > Healthcare > Payer",
                                default_tier_1L_chr    = "interv",
                                gt_high_not_ce_1L_lgl  = FALSE,
                                prio_subset_lbl_1L_chr = NULL,
                                exclude_lbl_1L_chr     = "medication-only interventions",
                                extra_tips_ls          = NULL) {
  low_lbl  <- paste0(currency_sym_1L_chr, transform_fmt_amt_chr(t_low_1L))
  high_lbl <- paste0(currency_sym_1L_chr, transform_fmt_amt_chr(t_high_1L))
  prob_lbl <- paste0(round(100 * prob_cut_1L), "%")
  def_note <- function(tier_1L) if (identical(default_tier_1L_chr, tier_1L)) " (Default opening view.)" else ""

  gt_high_txt <- if (isTRUE(gt_high_not_ce_1L_lgl)) {
    paste0(" Point estimates above ", high_lbl, " are scored Not CE under the upper-threshold rule.")
  } else {
    paste0(" Point estimates above ", high_lbl, " use probability/CI evidence against ", high_lbl, ".")
  }

  ext_col_name <- sprintf("Extended Cost (%s)", target_lbl_1L_chr)

  tips_ls <- list(
    `Record Set`                               = "Cohort slice shown in each row. One tier opens by default in interactive tabs.",
    `Studies`                                  = "Unique Study IDs present in this record set.",
    `Records`                                  = "Total extracted result rows retained in this record set.",
    `Agreed`                                   = "Rows where the reviewer verdict matches the automated CE rules exactly.",
    `Verify in Paper (No CI)`                  = "Plausible verdict match where no 95% CI or CE probability was extracted; verify uncertainty in the paper.",
    `Disagreements`                            = "Rows where reviewer and automated verdicts conflict without a missing-CI allowance.",
    `Other / Judgement / Not Scored`           = "Natural-unit results, ROI/BCR > 1 judgement calls, missing outcome units, or blank/not-reported rows.",
    `Exact Agreement`                          = "Share of rows in this record set where Reviewer Verdict equals Auto Verdict.",
    `Priority`                                 = "Review urgency: High (check source paper), Medium (verify assumption/parse), or Low (logged/resolved).",
    `Flag Source`                              = "Origin of the flag: Logged Review Note, Sheet Mismatch, Conversion Index, or Auto Extraction Check.",
    `Issue Type`                               = "Short category describing the extraction, currency, scope, or parsing issue.",
    `Author / Year`                            = "Canonical citation label pulled from study metadata (falls back to source sheet if missing).",
    `Study ID`                                 = "Unique paper identifier (Paper_id) linking rows to extraction sheets.",
    `Sheet Row / Ref`                          = "Summary sheet row number or reference tag (e.g., Citation, Conversion).",
    `Sheet Row`                                = "Summary sheet row number and within-row extracted record order (#).",
    `Comparison (Intervention vs. Comparator)` = "Intervention and comparator paired for this extracted row.",
    `Intervention`                             = "Cleaned Final_Intervention text from the locked dataset.",
    `Comparator`                               = "Cleaned Final_Comparator text from the locked dataset.",
    `Dropped / Flagged Comparator`             = "Comparator arm either dropped by the 1 per Intervention hierarchy or flagged as out of scope.",
    `Perspective`                              = paste0("Economic evaluation perspective. Tie-break preference: ", persp_order_lbl_1L_chr, "."),
    `Time Horizon`                             = "Evaluation follow-up or model horizon. Longer horizons rank first during deduplication.",
    `Evaluation Type`                          = "Plain-English evaluation class (QALY/DALY CUA, clinical CEA, Net Monetary Benefit, ROI/BCR).",
    `Outcome / Metric`                         = "Outcome measure paired with the reported economic statistic type.",
    `Extracted Result`                         = "Result text parsed into this row from the extraction summary cell.",
    `Reviewer Verdict`                         = "Cost-effectiveness verdict recorded by the human reviewer.",
    `Auto Verdict`                             = paste0("Automated rule verdict using ", low_lbl, " / ", high_lbl, " thresholds and ", prob_lbl, " probability cut-off.", gt_high_txt),
    `Review Status`                            = "Concise triage outcome comparing Reviewer Verdict against Auto Verdict.",
    `Why Flagged / Rule Basis`                 = "Plain-English explanation of the automated rule triggered and any parse warnings.",
    `What We Noticed`                          = "Specific discrepancy or parsing pattern detected for reviewer attention.",
    `Suggested Action`                         = "Recommended next check against the source paper or extraction sheet.",
    `Original Summary Cell`                    = "Raw summary text from the source extraction sheet (click 'Full text' to inspect in full).",
    `Sheet Check`                              = "Cross-check status comparing Summary and Extended extraction sheets.",
    `Check Status`                             = "Raw match/flag status reported by the sheet comparison check.",
    `Summary Sheet`                            = "Extracted value or raw text from the Summary sheet.",
    `Diff (%)`                                 = "Relative percentage difference between Summary and Extended sheet values.",
    `Audit Note`                               = "Additional context captured during sheet cross-checking.",
    `Index Flag`                               = "Quality flag assigned to the study's currency/CPI/PPP conversion record.",
    `Original Currency`                        = "Currency reported in the published study prior to conversion.",
    `Price Year`                               = "Costing / price year reported in the published study.",
    `Target Basis`                             = paste0("Target currency and price year for harmonisation (default: ", target_lbl_1L_chr, ")."),
    `Conversion Factor`                        = "Combined PPP/exchange and inflation multiplier applied to reach target basis.",
    `Flag Detail`                              = "Specific conversion or indexing flag raised for this study.",
    `Notes`                                    = "Additional notes from the currency/conversion audit table.",
    `Dropped Metric`                           = "Overlapping INMB/NMB/CBA/ROI metric dropped when an ICER row exists in the same cell.",
    `Dropped Result`                           = "Extracted result text for the dropped overlapping metric.",
    `Dropped Verdict`                          = "Reviewer verdict on the dropped overlapping metric.",
    `Kept Primary Metric in Same Cell`         = "Primary ICER metric retained in the same (Study, Comparison, Horizon, Perspective) cell.",
    `Selection Action`                         = "Audit outcome explaining why a row was dropped, kept as head-to-head only, or excluded as out of scope.",
    `Kept Comparison for This Intervention`    = "Winning comparison kept in '1 per Intervention' for the same Study x Intervention.",
    `Tier-0 Selection Note`                    = "Outcome of the '1 per Intervention' comparator hierarchy and scope-exclusion filter.",
    `Change Type`                              = "Whether a row was recovered from a prior lock or had its Reviewer Verdict updated.",
    `Previous Verdict`                         = "Reviewer verdict in the prior locked baseline.",
    `Updated Verdict`                          = "Reviewer verdict in the current locked dataset.",
    `Plain Explanation`                        = "Short summary describing what changed between locks.",
    `Primary (1/Interv)`                       = paste0("Yes if retained in '1 per Intervention' (1 best record per Study x Intervention; excludes ", exclude_lbl_1L_chr, ").", def_note("interv")),
    `Primary (1/Comp)`                         = paste0("Yes if retained in '1 per Comparison' (1 best record per Study x Intervention x Comparator).", def_note("primary")),
    `In Priority Set`                          = paste0("Yes if retained in 'Priority' (prefers ICER over overlapping INMB/CBA for the same outcome/cell).", def_note("priority"))
  )

  tips_ls[[ext_col_name]] <- paste0("Converted cost/value reported on the Extended sheet (", target_lbl_1L_chr, ").")

  if (!is.null(prio_subset_lbl_1L_chr) && nzchar(trimws(prio_subset_lbl_1L_chr))) {
    tips_ls[[prio_subset_lbl_1L_chr]] <- paste0("Yes if this row is also inside the supplied '", prio_subset_lbl_1L_chr, "' priority-perspective subset.")
  }

  if (!is.null(extra_tips_ls) && is.list(extra_tips_ls) && length(extra_tips_ls) > 0L) {
    tips_ls <- utils::modifyList(tips_ls, extra_tips_ls)
  }
  tips_ls
}

#' Build Australian vs. International Divergence Table
#'
#' Compares Australian and international cost-effectiveness rates and dominant evidence patterns across PF categories.
#'
#' @param aus_tb Tibble of Australian cohort summary counts grouped by `key_cols_chr`.
#' @param intl_tb Tibble of international cohort summary counts grouped by `key_cols_chr`.
#' @param pool_tb Tibble of pooled cohort summary counts grouped by `key_cols_chr`.
#' @param key_cols_chr Character vector of join key column names shared across cohort summary tables.
#'
#' @return Tibble detailing cohort percentages, percentage-point differences, and dominant patterns.
#' @export
make_hq_divergence_pf_tb <- function(aus_tb, intl_tb, pool_tb, key_cols_chr) {
  make_cohort_comparison_base_tb(
    aus_tb                      = aus_tb,
    intl_tb                     = intl_tb,
    pool_tb                     = pool_tb,
    key_cols_chr                = key_cols_chr,
    include_extended_pct_1L_lgl = TRUE
  ) %>%
    dplyr::mutate(
      Diff_Pct_CE        = round(.data[["Aus_Pct_CE"]] - .data[["Intl_Pct_CE"]], 1),
      Diff_Pct_Not_CE    = round(.data[["Aus_Pct_Not_CE"]] - .data[["Intl_Pct_Not_CE"]], 1),
      Diff_Pct_Uncertain = round(.data[["Aus_Pct_Uncertain"]] - .data[["Intl_Pct_Uncertain"]], 1),
      Diff_Pct_CE_Concl  = round(.data[["Aus_Pct_CE_Concl"]] - .data[["Intl_Pct_CE_Concl"]], 1),
      Aus_Dominant_Pattern = dplyr::case_when(
        .data[["Aus_Comparisons"]] == 0L ~ "No Aus Data",
        .data[["Aus_CE"]] > .data[["Aus_Not_CE"]] & .data[["Aus_CE"]] >= .data[["Aus_Uncertain"]] ~ "Predominantly CE",
        .data[["Aus_Not_CE"]] > .data[["Aus_CE"]] & .data[["Aus_Not_CE"]] >= .data[["Aus_Uncertain"]] ~ "Predominantly Not CE",
        .data[["Aus_Uncertain"]] > (.data[["Aus_CE"]] + .data[["Aus_Not_CE"]]) ~ "Predominantly Uncertain",
        TRUE ~ "Mixed / Split"
      ),
      Intl_Dominant_Pattern = dplyr::case_when(
        .data[["Intl_Comparisons"]] == 0L ~ "No Intl Data",
        .data[["Intl_CE"]] > .data[["Intl_Not_CE"]] & .data[["Intl_CE"]] >= .data[["Intl_Uncertain"]] ~ "Predominantly CE",
        .data[["Intl_Not_CE"]] > .data[["Intl_CE"]] & .data[["Intl_Not_CE"]] >= .data[["Intl_Uncertain"]] ~ "Predominantly Not CE",
        .data[["Intl_Uncertain"]] > (.data[["Intl_CE"]] + .data[["Intl_Not_CE"]]) ~ "Predominantly Uncertain",
        TRUE ~ "Mixed / Split"
      )
    ) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Fisher_P_3Way = if (isTRUE(.data[["Aus_Comparisons"]] > 0L && .data[["Intl_Comparisons"]] > 0L)) {
        mat3 <- matrix(
          c(.data[["Aus_CE"]], .data[["Aus_Not_CE"]], .data[["Aus_Uncertain"]],
            .data[["Intl_CE"]], .data[["Intl_Not_CE"]], .data[["Intl_Uncertain"]]),
          nrow = 2L, byrow = TRUE
        )
        tryCatch(round(stats::fisher.test(mat3)$p.value, 4), error = function(e) NA_real_)
      } else {
        NA_real_
      },
      Fisher_P_Concl = if (isTRUE(.data[["Aus_Conclusive_N"]] > 0L && .data[["Intl_Conclusive_N"]] > 0L)) {
        mat2 <- matrix(
          c(.data[["Aus_CE"]], .data[["Aus_Not_CE"]],
            .data[["Intl_CE"]], .data[["Intl_Not_CE"]]),
          nrow = 2L, byrow = TRUE
        )
        tryCatch(round(stats::fisher.test(mat2)$p.value, 4), error = function(e) NA_real_)
      } else {
        NA_real_
      }
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      Divergence_Status = dplyr::case_when(
        .data[["Aus_Comparisons"]] == 0L ~ "International Only",
        .data[["Intl_Comparisons"]] == 0L ~ "Australia Only",
        (.data[["Aus_Dominant_Pattern"]] == "Predominantly Not CE" & .data[["Intl_Dominant_Pattern"]] == "Predominantly CE") |
          (.data[["Aus_Dominant_Pattern"]] == "Predominantly CE" & .data[["Intl_Dominant_Pattern"]] == "Predominantly Not CE") ~
          "MAJOR: Opposite CE Verdict",
        !is.na(.data[["Diff_Pct_CE_Concl"]]) & abs(.data[["Diff_Pct_CE_Concl"]]) >= 30 ~
          "NOTABLE: >=30pp Conclusive CE Gap",
        abs(.data[["Diff_Pct_CE"]]) >= 25 ~
          "NOTABLE: >=25pp Overall CE Gap",
        abs(.data[["Diff_Pct_Uncertain"]]) >= 30 ~
          "NOTABLE: Uncertainty Rate Gap",
        TRUE ~ "Broadly Aligned"
      )
    ) %>%
    dplyr::arrange(
      dplyr::desc(.data[["Aus_Comparisons"]] > 0L & .data[["Intl_Comparisons"]] > 0L),
      dplyr::desc(abs(dplyr::coalesce(.data[["Diff_Pct_CE"]], 0))),
      dplyr::desc(.data[["Pooled_Papers"]])
    )
}

#' Audit Prior Inflation and Currency Adjustments
#'
#' Compares Summary and Extended numeric ratios against macro conversion factors to detect pre-adjusted estimates.
#'
#' @param he_pipe_ls Named list of upstream Stage 1-3 health-economic pipeline objects.
#' @param ratio_tol_dbl Numeric scalar relative tolerance around 1 used when testing whether ratios indicate prior adjustment.
#' @param infl_thresh_dbl Numeric scalar minimum relative ratio deviation from 1 required to classify an estimate as inflation-adjusted.
#'
#' @return Named list containing paper-level and row-level inflation audit tables.
#' @export
make_inflation_audit_ls <- function(
    he_pipe_ls,
    ratio_tol_dbl = 0.03,
    infl_thresh_dbl = 0.015
) {
  has_full_inf_cols <- !is.null(he_pipe_ls$qa_audit_tb) &&
    all(c("Metric", "Inflation_Status") %in% names(he_pipe_ls$qa_audit_tb))

  if (!has_full_inf_cols) {
    summary_tb <- if (!is.null(he_pipe_ls$master_ci_tb) &&
                      "CE_Inflation_Status" %in% names(he_pipe_ls$master_ci_tb)) {
      he_pipe_ls$master_ci_tb %>%
        dplyr::count(Inflation_Status = .data$CE_Inflation_Status, name = "n") %>%
        dplyr::mutate(Metric = "3_CE", .before = 1L)
    } else {
      tibble::tibble(Metric = character(), Inflation_Status = character(), n = integer())
    }
    return(list(summary_tb = summary_tb))
  }
  m_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(
      .master_row_id = dplyr::row_number(),
      Paper_id       = as.character(.data$Paper_id)
    )

  ext_cost_tb <- he_pipe_ls$ext_cost_out_tb %>%
    dplyr::filter(.data$Metric_Type == "Incremental_Cost") %>%
    dplyr::mutate(
      Paper_id   = as.character(.data$Paper_id),
      Ext_Source = "Extended"
    )

  ext_ce_tb <- he_pipe_ls$ext_ce_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id))

  # Compare against native Extended text (not Summary, which mirrors Master)
  if ("Ext_Source" %in% names(ext_ce_tb)) {
    ext_ce_native_tb <- dplyr::filter(ext_ce_tb, .data$Ext_Source == "Extended")
  } else {
    ext_ce_native_tb <- ext_ce_tb
  }

  norm_str <- function(x) {
    stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), "")))
  }

  strip_tag_prefix <- function(x) {
    stringr::str_squish(stringr::str_remove(dplyr::coalesce(as.character(x), ""), "^\\[[^\\]]+\\]\\s*"))
  }

  safe_ratio_dbl <- function(num, den) {
    if (is.na(num) || is.na(den) || abs(den) < 1e-6) return(NA_real_)
    num / den
  }

  # Match a single Master row to its native Extended counterpart
  find_native_ext_row <- function(row_df, cand_tb, matched_txt, m_pt) {
    pid <- row_df$Paper_id[1L]
    sub_tb <- cand_tb[cand_tb$Paper_id == pid, , drop = FALSE]
    if (nrow(sub_tb) == 0L) return(NULL)

    if ("Ext_Analysis_Type" %in% names(sub_tb) &&
        any(dplyr::coalesce(sub_tb$Ext_Analysis_Type, "Base_Case") == "Base_Case")) {
      sub_tb <- sub_tb[dplyr::coalesce(sub_tb$Ext_Analysis_Type, "Base_Case") == "Base_Case", , drop = FALSE]
    }

    # 1. Exact text match if Matched_*_Ext_Text already points to an Extended line
    clean_mtxt <- strip_tag_prefix(matched_txt)
    if (nzchar(clean_mtxt) && !stringr::str_starts(clean_mtxt, "AMBIGUOUS_TIE:")) {
      exact_hit <- which(stringr::str_squish(as.character(sub_tb$Ext_Metric_Text)) == clean_mtxt)
      if (length(exact_hit) >= 1L) return(sub_tb[exact_hit[1L], , drop = FALSE])
    }

    # 2. Context-compatible fallback (needed when CE matched Summary instead of Extended)
    m_persp <- norm_str(row_df$Perspective[1L])
    m_horiz <- norm_str(row_df$Time_Horizon[1L])
    m_meas  <- norm_str(row_df$Outcome_Measure[1L])

    if (nzchar(m_persp) && m_persp != "unspecified_multi_perspective") {
      keep_p <- !nzchar(norm_str(sub_tb$Ext_Perspective)) | norm_str(sub_tb$Ext_Perspective) == m_persp
      if (any(keep_p)) sub_tb <- sub_tb[keep_p, , drop = FALSE]
    }
    if (nzchar(m_horiz)) {
      keep_h <- !nzchar(norm_str(sub_tb$Ext_Time_Horizon)) | norm_str(sub_tb$Ext_Time_Horizon) == m_horiz
      if (any(keep_h)) sub_tb <- sub_tb[keep_h, , drop = FALSE]
    }
    if (nzchar(m_meas) && "Ext_Outcome_Measure" %in% names(sub_tb)) {
      keep_m <- !nzchar(norm_str(sub_tb$Ext_Outcome_Measure)) | norm_str(sub_tb$Ext_Outcome_Measure) == m_meas
      if (any(keep_m)) sub_tb <- sub_tb[keep_m, , drop = FALSE]
    }

    if (nrow(sub_tb) == 1L) return(sub_tb[1L, , drop = FALSE])

    # 3. If multiple native Extended rows remain, pick the one with closest plausible CPI ratio
    if (!is.na(m_pt) && abs(m_pt) > 1e-6) {
      ratios <- vapply(sub_tb$Ext_Point_Estimate, function(e) safe_ratio_dbl(m_pt, e), numeric(1L))
      plaus  <- which(!is.na(ratios) & ratios >= 0.90 & ratios <= 2.20)
      if (length(plaus) == 1L) return(sub_tb[plaus[1L], , drop = FALSE])
      if (length(plaus) > 1L) {
        best <- plaus[which.min(abs(ratios[plaus] - 1.15))]
        return(sub_tb[best, , drop = FALSE])
      }
    }

    NULL
  }

  build_metric_audit_tb <- function(metric_lbl) {
    is_cost <- identical(metric_lbl, "Cost")
    cand_tb <- if (is_cost) ext_cost_tb else ext_ce_native_tb

    rows_ls <- lapply(seq_len(nrow(m_tb)), function(i) {
      r <- m_tb[i, , drop = FALSE]

      m_pt    <- suppressWarnings(as.numeric(if (is_cost) r$Master_Orig_Cost[1L] else r$Master_Orig_CE[1L]))
      m_pt_st <- if (is_cost) NA_character_ else as.character(r$Cost_Effectiveness_Status[1L])
      m_lo    <- suppressWarnings(as.numeric(if (is_cost) r$Cost_CI_Lower[1L] else r$CE_CI_Lower[1L]))
      m_hi    <- suppressWarnings(as.numeric(if (is_cost) r$Cost_CI_Upper[1L] else r$CE_CI_Upper[1L]))
      m_lo_st <- as.character(if (is_cost) r$Cost_CI_Lower_Status[1L] else r$CE_CI_Lower_Status[1L])
      m_hi_st <- as.character(if (is_cost) r$Cost_CI_Upper_Status[1L] else r$CE_CI_Upper_Status[1L])
      ci_src  <- as.character(if (is_cost) r$Cost_CI_Source[1L] else r$CE_CI_Source[1L])
      pt_src  <- as.character(if (is_cost) r$Cost_Point_Source[1L] else r$CE_Point_Source[1L])
      m_txt   <- as.character(if (is_cost) r$Matched_Cost_Ext_Text[1L] else r$Matched_CE_Ext_Text[1L])

      # Only audit rows where Master actually supplied a point estimate or qualitative CE status
      has_master_pt <- !is.na(m_pt) || (!is_cost && dplyr::coalesce(m_pt_st, "") %in% c("Dominant", "Dominated", "Similar"))
      if (!has_master_pt) return(NULL)

      ext_row <- find_native_ext_row(r, cand_tb, m_txt, m_pt)
      if (is.null(ext_row)) return(NULL)

      e_pt    <- suppressWarnings(as.numeric(ext_row$Ext_Point_Estimate[1L]))
      e_lo    <- suppressWarnings(as.numeric(ext_row$Ext_CI_Lower[1L]))
      e_hi    <- suppressWarnings(as.numeric(ext_row$Ext_CI_Upper[1L]))
      e_lo_st <- as.character(ext_row$Ext_CI_Lower_Status[1L])
      e_hi_st <- as.character(ext_row$Ext_CI_Upper_Status[1L])
      e_txt   <- as.character(ext_row$Ext_Metric_Text[1L])

      pt_ratio <- safe_ratio_dbl(m_pt, e_pt)

      # Bound & width ratios
      both_num_ci <- identical(m_lo_st, "Numeric") && identical(m_hi_st, "Numeric") &&
        identical(e_lo_st, "Numeric") && identical(e_hi_st, "Numeric") &&
        !is.na(m_lo) && !is.na(m_hi) && !is.na(e_lo) && !is.na(e_hi)

      lo_ratio <- if (identical(m_lo_st, "Numeric") && identical(e_lo_st, "Numeric")) {
        safe_ratio_dbl(m_lo, e_lo)
      } else {
        NA_real_
      }
      hi_ratio <- if (identical(m_hi_st, "Numeric") && identical(e_hi_st, "Numeric")) {
        safe_ratio_dbl(m_hi, e_hi)
      } else {
        NA_real_
      }
      width_ratio <- if (both_num_ci && (e_hi - e_lo) > 1e-9) {
        (m_hi - m_lo) / (e_hi - e_lo)
      } else {
        NA_real_
      }

      # Prefer width_ratio (zero-crossing safe); fall back to single numeric bound (e.g. [Dominant, $X])
      eff_ci_ratio <- dplyr::coalesce(width_ratio, hi_ratio, lo_ratio)

      # Check internal bound consistency when both bounds have ratios (catches 1-sided edits)
      bounds_agree <- TRUE
      if (!is.na(lo_ratio) && !is.na(hi_ratio) && abs(hi_ratio) > 1e-6) {
        bounds_agree <- (abs(lo_ratio - hi_ratio) / max(abs(lo_ratio), abs(hi_ratio))) <= (2 * ratio_tol_dbl)
      }

      ext_curr <- get_currency_code(e_txt)

      pt_adj <- !is.na(pt_ratio) && pt_ratio > 0 && abs(pt_ratio - 1) > infl_thresh_dbl
      ci_unadj <- !is.na(eff_ci_ratio) && abs(eff_ci_ratio - 1) <= ratio_tol_dbl
      ci_matches_pt <- !is.na(pt_ratio) && !is.na(eff_ci_ratio) && pt_ratio > 0 &&
        (abs(eff_ci_ratio - pt_ratio) / pt_ratio) <= ratio_tol_dbl

      status_lbl <- dplyr::case_when(
        !is.na(pt_ratio) && pt_ratio < 0 ~ "Sign_Mismatch",
        dplyr::coalesce(ci_src, "") == "Extended_Backfill" && pt_adj ~ "Backfill_Mismatch_Risk",
        pt_adj && !is.na(eff_ci_ratio) && ci_matches_pt && bounds_agree ~ "Both_Pt_and_CI_Adjusted",
        pt_adj && !is.na(eff_ci_ratio) && ci_unadj ~ "Point_Adjusted_CI_Unadjusted",
        pt_adj && !is.na(eff_ci_ratio) ~ "Adjusted_But_CI_Ratio_Differs",
        pt_adj && is.na(eff_ci_ratio) ~ "Point_Adjusted_No_Numeric_CI_Pair",
        !is.na(pt_ratio) && !pt_adj && !is.na(eff_ci_ratio) && ci_unadj ~ "Neither_Adjusted_Same_Scale",
        !is.na(pt_ratio) && !pt_adj && !is.na(eff_ci_ratio) ~ "Point_Unadjusted_CI_Differs",
        !is.na(pt_ratio) && !pt_adj && is.na(eff_ci_ratio) ~ "Same_Pt_No_Numeric_CI_Pair",
        is.na(pt_ratio) && !is.na(eff_ci_ratio) && abs(eff_ci_ratio - 1) > infl_thresh_dbl ~ "Qual_Pt_CI_Adjusted",
        is.na(pt_ratio) && !is.na(eff_ci_ratio) ~ "Qual_Pt_CI_Unadjusted",
        TRUE ~ "Qualitative_Only"
      )

      tibble::tibble(
        Paper_id           = r$Paper_id[1L],
        Metric             = metric_lbl,
        Perspective        = as.character(r$Perspective[1L]),
        Time_Horizon       = as.character(r$Time_Horizon[1L]),
        Outcome_Measure    = as.character(r$Outcome_Measure[1L]),
        Pt_Source          = pt_src,
        CI_Source          = ci_src,
        Master_Pt          = m_pt,
        Ext_Pt             = e_pt,
        Pt_Ratio           = round(pt_ratio, 4L),
        Master_CI_Lo       = m_lo,
        Master_CI_Hi       = m_hi,
        Ext_CI_Lo          = e_lo,
        Ext_CI_Hi          = e_hi,
        CI_Lo_Ratio        = round(lo_ratio, 4L),
        CI_Hi_Ratio        = round(hi_ratio, 4L),
        CI_Width_Ratio     = round(width_ratio, 4L),
        Effective_CI_Ratio = round(eff_ci_ratio, 4L),
        Ext_Currency       = ext_curr,
        Inflation_Status   = status_lbl,
        Ext_Metric_Text    = e_txt
      )
    })

    dplyr::bind_rows(rows_ls)
  }

  detail_tb <- dplyr::bind_rows(
    build_metric_audit_tb("Cost"),
    build_metric_audit_tb("CE")
  )

  status_counts_tb <- detail_tb %>%
    dplyr::count(.data$Metric, .data$Inflation_Status, sort = TRUE)

  paper_summary_tb <- detail_tb %>%
    dplyr::group_by(.data$Paper_id, .data$Metric) %>%
    dplyr::summarise(
      N_Rows              = dplyr::n(),
      Ext_Currency        = paste(unique(stats::na.omit(.data$Ext_Currency)), collapse = ", "),
      Median_Pt_Ratio     = round(stats::median(.data$Pt_Ratio, na.rm = TRUE), 4L),
      Median_CI_Ratio     = round(stats::median(.data$Effective_CI_Ratio, na.rm = TRUE), 4L),
      N_Both_Adjusted     = sum(.data$Inflation_Status == "Both_Pt_and_CI_Adjusted"),
      N_Pt_Only_Adjusted  = sum(.data$Inflation_Status == "Point_Adjusted_CI_Unadjusted"),
      N_Backfill_Risk     = sum(.data$Inflation_Status == "Backfill_Mismatch_Risk"),
      N_Same_Scale        = sum(.data$Inflation_Status == "Neither_Adjusted_Same_Scale"),
      Statuses            = paste(unique(.data$Inflation_Status), collapse = "; "),
      .groups             = "drop"
    )

  list(
    status_counts_tb = status_counts_tb,
    paper_summary_tb = paper_summary_tb,
    detail_tb        = detail_tb
  )
}

#' Diff two workbook snapshots for Report 1 (Input Lineage)
#'
#' @param prev_path_1L_chr Path to earlier or author-side Excel snapshot.
#' @param curr_path_1L_chr Path to current compendium Excel workbook.
#' @param prev_sheet_1L_chr Sheet name or 1-based index for prev_path_1L_chr.
#' @param curr_sheet_1L_chr Sheet name or 1-based index for curr_path_1L_chr.
#' @param key_cols_chr Columns used to align records across snapshots.
#' @return Tibble flagging Added, Dropped, Modified_Field, and Unchanged rows.
#' @export
make_input_lineage_diff_tb <- function(prev_path_1L_chr,
                                       curr_path_1L_chr,
                                       prev_sheet_1L_chr = 1L,
                                       curr_sheet_1L_chr = prev_sheet_1L_chr,
                                       key_cols_chr = c("Paper_id", "Final_Intervention",
                                                        "Final_Comparator", "Perspective",
                                                        "Outcome_Measure")) {
  read_snap <- function(path_1L_chr, sheet_1L_chr, tag_1L_chr) {
    if (!file.exists(path_1L_chr)) {
      stop("Snapshot file not found: ", path_1L_chr, call. = FALSE)
    }
    raw_tb <- readxl::read_excel(path_1L_chr, sheet = sheet_1L_chr, col_types = "text") |>
      dplyr::mutate(.excel_row = dplyr::row_number() + 1L)
    pid_hit <- which(tolower(gsub("[_\\s]+", "", names(raw_tb), perl = TRUE)) == "paperid")
    if (length(pid_hit) >= 1L && !"Paper_id" %in% names(raw_tb)) {
      names(raw_tb)[pid_hit[1L]] <- "Paper_id"
    }
    message(sprintf("[%s] %s | sheet='%s' | %d rows x %d cols",
                    tag_1L_chr, basename(path_1L_chr), as.character(sheet_1L_chr),
                    nrow(raw_tb), ncol(raw_tb) - 1L))
    raw_tb |> dplyr::mutate(.source_file = basename(path_1L_chr), .snapshot = tag_1L_chr)
  }

  prev_tb <- read_snap(prev_path_1L_chr, prev_sheet_1L_chr, "prev")
  curr_tb <- read_snap(curr_path_1L_chr, curr_sheet_1L_chr, "curr")

  usable_keys <- intersect(key_cols_chr, intersect(names(prev_tb), names(curr_tb)))
  if (length(usable_keys) == 0L) {
    stop("No shared key columns found between snapshots.", call. = FALSE)
  }
  compare_cols <- setdiff(
    intersect(names(prev_tb), names(curr_tb)),
    c(".excel_row", ".source_file", ".snapshot", ".join_key", ".dup_idx")
  )
  message(sprintf("Aligned on %d key(s): %s | Comparing %d shared col(s)",
                  length(usable_keys), paste(usable_keys, collapse = ", "), length(compare_cols)))
  if (length(usable_keys) == 1L && identical(usable_keys, "Paper_id")) {
    warning("Diff aligned on Paper_id only; check column names before trusting row pairings.", call. = FALSE)
  }

  norm_val <- function(x) {
    x <- as.character(x)
    x <- gsub("[\\r\\n\\t]+", " ", x, perl = TRUE)
    x <- trimws(gsub("\\s+", " ", x, perl = TRUE))
    tolower(dplyr::coalesce(x, ""))
  }

  add_key <- function(df) {
    parts <- lapply(usable_keys, function(k) norm_val(df[[k]]))
    key_str <- do.call(paste, c(parts, sep = " || "))
    df |>
      dplyr::mutate(.join_key = key_str) |>
      dplyr::group_by(.data$.join_key) |>
      dplyr::mutate(.dup_idx = dplyr::row_number()) |>
      dplyr::ungroup()
  }

  p_key <- add_key(prev_tb)
  c_key <- add_key(curr_tb)

  joined <- dplyr::full_join(
    p_key, c_key,
    by = c(".join_key", ".dup_idx"),
    suffix = c("_prev", "_curr")
  )

  diff_vec <- vapply(seq_len(nrow(joined)), function(i) {
    rp <- joined$.excel_row_prev[i]
    rc <- joined$.excel_row_curr[i]
    if (is.na(rp) || is.na(rc)) return("")
    changed <- vapply(compare_cols, function(col) {
      vp <- norm_val(joined[[paste0(col, "_prev")]][i])
      vc <- norm_val(joined[[paste0(col, "_curr")]][i])
      if (identical(vp, vc)) "" else paste0(col, ": [", vp, "] -> [", vc, "]")
    }, character(1))
    paste(changed[nzchar(changed)], collapse = " | ")
  }, character(1))

  pid_col_p <- if ("Paper_id_prev" %in% names(joined)) joined$Paper_id_prev else NA_character_
  pid_col_c <- if ("Paper_id_curr" %in% names(joined)) joined$Paper_id_curr else NA_character_

  tibble::tibble(
    Paper_id       = dplyr::coalesce(pid_col_c, pid_col_p),
    Prev_Excel_Row = joined$.excel_row_prev,
    Curr_Excel_Row = joined$.excel_row_curr,
    Status = dplyr::case_when(
      is.na(joined$.excel_row_prev) ~ "Added",
      is.na(joined$.excel_row_curr) ~ "Dropped",
      nzchar(diff_vec)              ~ "Modified_Field",
      TRUE                          ~ "Unchanged"
    ),
    Changed_Fields = diff_vec,
    Join_Key       = joined$.join_key
  ) |>
    dplyr::arrange(factor(.data$Status,
                          levels = c("Dropped", "Modified_Field", "Added", "Unchanged")),
                   .data$Paper_id)
}


#' Make Tab 5B Audited Comparator Drops & Out-of-Scope Exclusions table
#' @param base_tb Reviewer base tibble.
#' @param prio_subset_lbl_1L_chr Optional display header for priority-perspective subset column.
#' @param exclude_reason_1L_chr Audit label matching `add_record_tier_flags_tb()`.
#' @return Audit tibble of comparator drops, kept H2H-only rows, and excluded arms.
#' @export
make_interv_dropped_tb <- function(base_tb,
                                   prio_subset_lbl_1L_chr = NULL,
                                   exclude_reason_1L_chr  = "Excluded: medication-only intervention (out of scope)") {
  act_ord <- c(
    exclude_reason_1L_chr,
    "Excluded: umbrella / overview row (has explicit arm rows)",
    "Excluded: malformed fragment label",
    "Excluded: control / reference arm as intervention",
    "Kept (head-to-head comparator only)",
    "Dropped: active head-to-head comparator",
    "Dropped: active head-to-head comparator (abbreviated arm)",
    "Dropped: secondary to TAU / Standard care",
    "Dropped: secondary to Waitlist / No treatment",
    "Dropped: more complex combination comparator",
    "Dropped: psychotherapy comparator vs. pharmacotherapy",
    "Dropped: secondary comparator (tier hierarchy)"
  )

  grp_tb <- base_tb |>
    dplyr::mutate(.intv_key = paste(.data[["Study_ID"]], tolower(stringr::str_squish(.data[["Intervention"]])), sep = "||"))

  kept_lookup <- grp_tb |>
    dplyr::filter(.data[["In_Interv_1perInt_lgl"]]) |>
    dplyr::group_by(.data[[".intv_key"]]) |>
    dplyr::summarise(
      Kept_Comp_Info = dplyr::first(paste0(
        "vs. ", .data[["Comparator"]], " (", .data[["Perspective"]], ", ", .data[["Time_Horizon"]], "): ",
        .data[["Outcome_Metric"]], " — ", .data[["Extracted_Result"]], " [", .data[["Reviewer_Verdict"]], "]"
      )),
      .groups = "drop"
    )

  audit_tb <- grp_tb |>
    dplyr::filter(
      !(.data[["Drop_Reason_Tier0"]] %in% c("Kept", "Dropped: alternate horizon/perspective/metric (same comparator)"))
    ) |>
    dplyr::left_join(kept_lookup, by = ".intv_key") |>
    dplyr::mutate(
      .aord = dplyr::coalesce(match(.data[["Drop_Reason_Tier0"]], act_ord), 99L),
      Kept_Display = dplyr::case_when(
        .data[["Is_Excluded_Interv_lgl"]] ~ "Excluded from 1/Interv, 1/Comp & Priority (out of scope)",
        .data[["Drop_Reason_Tier0"]] %in% c(
          "Excluded: umbrella / overview row (has explicit arm rows)",
          "Excluded: malformed fragment label",
          "Excluded: control / reference arm as intervention"
        ) ~ "Excluded from 1/Interv, 1/Comp & Priority (import artifact)",
        .data[["Drop_Reason_Tier0"]] == "Kept (head-to-head comparator only)" ~ "Kept itself (only head-to-head comparator available in this study)",
        .data[["Drop_Reason_Tier0"]] == "Dropped: active head-to-head comparator (abbreviated arm)" ~ "Dropped from 1/Interv (abbreviated arm matches a kept non-H2H arm)",
        TRUE ~ dplyr::coalesce(.data[["Kept_Comp_Info"]], "\u2014")
      )
    ) |>
    dplyr::arrange(.data[[".aord"]], .data[["Author_Year"]], .data[["Intervention"]], .data[["Sheet_Row"]])

  out_tb <- dplyr::transmute(
    audit_tb,
    `Selection Action`                      = .data[["Drop_Reason_Tier0"]],
    `Author / Year`                         = .data[["Author_Year"]],
    `Study ID`                              = .data[["Study_ID"]],
    `Intervention`                          = .data[["Intervention"]],
    `Dropped / Flagged Comparator`          = .data[["Comparator"]],
    `Perspective`                           = .data[["Perspective"]],
    `Time Horizon`                          = .data[["Time_Horizon"]],
    `Outcome / Metric`                      = .data[["Outcome_Metric"]],
    `Extracted Result`                      = .data[["Extracted_Result"]],
    `Reviewer Verdict`                      = .data[["Reviewer_Verdict"]],
    `Kept Comparison for This Intervention` = .data[["Kept_Display"]],
    `Sheet Row`                             = .data[["Sheet_Row"]]
  )
  add_optional_prio_col_tb(out_tb, audit_tb, prio_subset_lbl_1L_chr)
}

#' Build Standardised Intervention Menu Table
#'
#' Maps raw intervention and nomination fields onto the standardised EAG intervention menu schema.
#'
#' @param tb Input tibble to transform or prepare.
#' @param map_ls Named list mapping standardised intervention menu fields to raw input column names.
#' @param expand_pf_tokens_1L_lgl Logical scalar; whether multi-valued PF category tokens should be split into individual rows.
#'
#' @return Tibble of standardised intervention menu records.
#' @export
make_intervention_menu_tb <- function(tb, map_ls, expand_pf_tokens_1L_lgl = TRUE) {
  get_clean_str <- function(df, col_1L, fallback_1L) {
    if (is.null(col_1L) || is.na(col_1L) || !col_1L %in% names(df)) {
      return(rep(fallback_1L, nrow(df)))
    }
    x <- transform_to_clean_pipe_tokens_chr(df[[col_1L]])
    dplyr::if_else(is.na(x) | x %in% c("", "NA", "TBD", "None / NA"), fallback_1L, x)
  }

  intv_type_col_1L <- if (!is.null(map_ls[["intv_type"]])) map_ls[["intv_type"]] else map_ls[["pf_subcat"]]

  unique_aus_total_1L  <- sum(tb[["Cohort"]] == "Australia", na.rm = TRUE)
  unique_intl_total_1L <- sum(tb[["Cohort"]] == "International", na.rm = TRUE)

  work_tb <- tb %>%
    dplyr::mutate(
      .row_id                = dplyr::row_number(),
      PF_Category            = get_clean_str(., map_ls[["pf_cat"]], "Other"),
      .intv_type_raw         = get_clean_str(., intv_type_col_1L, "General / Unspecified"),
      Intervention_Type      = transform_to_norm_intv_type_chr(.data[[".intv_type_raw"]]),
      Intervention           = get_clean_str(., map_ls[["intervention"]], "Unspecified"),
      Intervention_Desc_Raw  = get_clean_str(., map_ls[["intv_desc"]], NA_character_),
      Disorder               = get_clean_str(., map_ls[["disorder"]], "Unspecified"),
      Severity               = get_clean_str(., map_ls[["severity"]], "Unspecified"),
      Population             = get_clean_str(., map_ls[["population"]], "Unspecified"),
      Nominated_Raw          = get_clean_str(., map_ls[["nominated"]], NA_character_),
      .ce_raw                = stringr::str_squish(dplyr::coalesce(as.character(.data[["CE_Classification"]]), "Uncertain")),
      .ce_bucket             = dplyr::case_when(
        stringr::str_detect(.data[[".ce_raw"]], stringr::regex("uncertain", ignore_case = TRUE)) ~ "Uncertain",
        stringr::str_detect(.data[[".ce_raw"]], "^CE(\\s|$|\\()") | .data[[".ce_raw"]] == "Marginally CE" ~ "CE",
        stringr::str_detect(.data[[".ce_raw"]], "^Not CE") ~ "Not_CE",
        TRUE ~ "Uncertain"
      )
    )

  if (isTRUE(expand_pf_tokens_1L_lgl)) {
    work_tb <- work_tb %>%
      tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
      dplyr::mutate(PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]])) %>%
      dplyr::distinct(.data[[".row_id"]], .data[["PF_Category"]], .keep_all = TRUE)
  } else {
    work_tb <- work_tb %>%
      dplyr::mutate(PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]]))
  }

  grp_vars_chr <- c("PF_Category", "Intervention_Type", "Intervention", "Disorder", "Severity", "Population")

  menu_tb <- work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Aus_Papers             = dplyr::n_distinct(.data[["Paper_id"]][.data[["Cohort"]] == "Australia"]),
      Aus_Total              = sum(.data[["Cohort"]] == "Australia"),
      Aus_CE_N               = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "CE"),
      Aus_Not_CE_N           = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "Not_CE"),
      Aus_Unc_N              = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "Uncertain"),

      Intl_Papers            = dplyr::n_distinct(.data[["Paper_id"]][.data[["Cohort"]] == "International"]),
      Intl_Total             = sum(.data[["Cohort"]] == "International"),
      Intl_CE_N              = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "CE"),
      Intl_Not_CE_N          = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "Not_CE"),
      Intl_Unc_N             = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "Uncertain"),

      Nominated              = make_summary_of_extra_col(.data[["Nominated_Raw"]]),
      Specific_Interventions = make_summary_of_extra_col(.data[["Intervention_Desc_Raw"]], sep_1L = " || "),
      .groups                = "drop"
    ) %>%
    dplyr::mutate(
      Aus_Already_Assessed = .data[["Aus_Total"]] >= 1L,
      Aus_CE_Str           = make_formatted_n_pct(.data[["Aus_CE_N"]], .data[["Aus_Total"]]),
      Aus_Not_CE_Str       = make_formatted_n_pct(.data[["Aus_Not_CE_N"]], .data[["Aus_Total"]]),
      Aus_Unc_Str          = make_formatted_n_pct(.data[["Aus_Unc_N"]], .data[["Aus_Total"]]),
      Intl_CE_Str          = make_formatted_n_pct(.data[["Intl_CE_N"]], .data[["Intl_Total"]]),
      Intl_Not_CE_Str      = make_formatted_n_pct(.data[["Intl_Not_CE_N"]], .data[["Intl_Total"]]),
      Intl_Unc_Str         = make_formatted_n_pct(.data[["Intl_Unc_N"]], .data[["Intl_Total"]])
    ) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )

  attr(menu_tb, "unique_aus_total")  <- unique_aus_total_1L
  attr(menu_tb, "unique_intl_total") <- unique_intl_total_1L
  attr(menu_tb, "expanded_pf_cats")  <- isTRUE(expand_pf_tokens_1L_lgl)
  menu_tb
}

#' Run International Cohort QA Audit
#'
#' Reconciles raw international summary counts against cleaned and classified pipeline outputs.
#'
#' @param intl_summary_tb Tibble summarising international comparison counts by category.
#' @param pipe_intl_ls Named list of intermediate international pipeline objects.
#' @param clean_intl_tb Tibble of cleaned international comparison records prior to classification.
#' @param classified_intl_tb Tibble of classified international cost-effectiveness comparisons.
#'
#' @return Named list of international QA audit tables and discrepancy checks.
#' @export
make_intl_qa_audit_ls <- function(intl_summary_tb, pipe_intl_ls, clean_intl_tb, classified_intl_tb) {
  retention_tb <- tibble::tibble(
    Stage = c(
      "0. Raw intl_summary_tb",
      "1. Stage 1 master_tb",
      "2. Stage 4 master_ci_tb",
      "3. Clean filtered (clean_intl_tb)",
      "4. Final classified (classified_intl_tb)"
    ),
    Rows = c(
      nrow(intl_summary_tb),
      nrow(pipe_intl_ls[["stage1_ls"]][["master_tb"]]),
      nrow(pipe_intl_ls[["stage4_ls"]][["master_ci_tb"]]),
      nrow(clean_intl_tb),
      nrow(classified_intl_tb)
    ),
    Unique_Papers = c(
      dplyr::n_distinct(stringr::str_squish(as.character(intl_summary_tb[["paper_id"]]))),
      dplyr::n_distinct(pipe_intl_ls[["stage1_ls"]][["master_tb"]][["Paper_id"]]),
      dplyr::n_distinct(pipe_intl_ls[["stage4_ls"]][["master_ci_tb"]][["Paper_id"]]),
      dplyr::n_distinct(clean_intl_tb[["Paper_id"]]),
      dplyr::n_distinct(classified_intl_tb[["Paper_id"]])
    )
  )

  reviewer_agreement_tb <- tibble::tibble(
    Total_Rows         = nrow(classified_intl_tb),
    Reviewer_Populated = if ("CE_Code_Reviewer" %in% names(classified_intl_tb)) {
      sum(!is.na(classified_intl_tb[["CE_Code_Reviewer"]]))
    } else {
      0L
    },
    Exact_Match = if ("CE_Algo_Matches_Reviewer_lgl" %in% names(classified_intl_tb)) {
      sum(classified_intl_tb[["CE_Algo_Matches_Reviewer_lgl"]], na.rm = TRUE)
    } else {
      NA_integer_
    },
    Algo_Needs_Escalation = if ("CE_Needs_Escalation_Algo_lgl" %in% names(classified_intl_tb)) {
      sum(classified_intl_tb[["CE_Needs_Escalation_Algo_lgl"]], na.rm = TRUE)
    } else if ("CE_Needs_Escalation_lgl" %in% names(classified_intl_tb)) {
      sum(classified_intl_tb[["CE_Needs_Escalation_lgl"]], na.rm = TRUE)
    } else {
      NA_integer_
    }
  )

  non_aud_rows_tb <- classified_intl_tb %>%
    dplyr::filter(stringr::str_detect(
      dplyr::coalesce(.data[["Final_Result_Text"]], ""),
      "[\u20ac\u00a3\u00a5]|\\b(EUR|GBP|USD|CAD|SEK|NOK|DKK|CHF|JPY|KRW)\\b"
    )) %>%
    dplyr::select("Paper_id", "Country", "Cost_Effectiveness_Status", "Cost_Effectiveness_Value", "Final_Result_Text")

  list(
    retention_tb          = retention_tb,
    reviewer_agreement_tb = reviewer_agreement_tb,
    non_aud_rows_tb       = non_aud_rows_tb
  )
}

#' Make landscape flextable for one Intervention Type subsection
#'
#' @param sub_tb Subset of `menu_tb` for a single Intervention Type.
#' @param fn_labels_chr Optional character vector of row footnote labels.
#' @param font_1L Optional character vector specifying font face.
#' @param font_size_dbl Optional character vector specifying font size.
#' @param header_bg_1L Optional character vector specifying header background.
#' @return A `flextable` object, or `NULL` if `sub_tb` is empty.
#' @export
make_intv_type_menu_ft <- function(sub_tb, fn_labels_chr = NULL,
                                   font_1L       = NULL,
                                   font_size_dbl = NULL,
                                   header_bg_1L  = "#1E293B") {
  if (is.null(sub_tb) || !is.data.frame(sub_tb) || nrow(sub_tb) == 0L) return(NULL)

  n_rows      <- nrow(sub_tb)
  cat_raw_chr <- dplyr::coalesce(as.character(sub_tb[["Intervention"]]), "\u2014")
  if (!is.null(fn_labels_chr) && length(fn_labels_chr) == n_rows) {
    has_lbl_lgl <- !is.na(fn_labels_chr) & nzchar(trimws(fn_labels_chr))
    fmt_lbl_chr <- ifelse(
      grepl("^\\(.*\\)$", trimws(fn_labels_chr)),
      trimws(fn_labels_chr),
      paste0("(", trimws(fn_labels_chr), ")")
    )
    cat_lbl_chr <- ifelse(has_lbl_lgl, paste(cat_raw_chr, fmt_lbl_chr), cat_raw_chr)
  } else {
    cat_lbl_chr <- cat_raw_chr
  }

  disp_tb <- tibble::tibble(
    Category           = cat_lbl_chr,
    Disorder           = dplyr::coalesce(as.character(sub_tb[["Disorder"]]), "\u2014"),
    Severity           = dplyr::coalesce(as.character(sub_tb[["Severity"]]), "\u2014"),
    Population         = dplyr::coalesce(as.character(sub_tb[["Population"]]), "\u2014"),
    Aus_Total          = as.integer(dplyr::coalesce(sub_tb[["Aus_Total"]], 0L)),
    Aus_CE_Str         = dplyr::coalesce(as.character(sub_tb[["Aus_CE_Str"]]), "\u2014"),
    Aus_Not_CE_Str     = dplyr::coalesce(as.character(sub_tb[["Aus_Not_CE_Str"]]), "\u2014"),
    Aus_Unc_Str        = dplyr::coalesce(as.character(sub_tb[["Aus_Unc_Str"]]), "\u2014"),
    Intl_Total         = as.integer(dplyr::coalesce(sub_tb[["Intl_Total"]], 0L)),
    Intl_CE_Str        = dplyr::coalesce(as.character(sub_tb[["Intl_CE_Str"]]), "\u2014"),
    Intl_Not_CE_Str    = dplyr::coalesce(as.character(sub_tb[["Intl_Not_CE_Str"]]), "\u2014"),
    Intl_Unc_Str       = dplyr::coalesce(as.character(sub_tb[["Intl_Unc_Str"]]), "\u2014"),
    Eff_Total          = as.integer(dplyr::coalesce(sub_tb[["Eff_Total"]], 0L)),
    Effective_Overall  = dplyr::coalesce(as.character(sub_tb[["Effective_Overall"]]), "\u2014"),
    Variation_Features = dplyr::coalesce(as.character(sub_tb[["Variation_Features"]]), "\u2014"),
    Nominated          = dplyr::coalesce(as.character(sub_tb[["Nominated"]]), "\u2014")
  )

  col_widths_dbl <- c(
    1.35, 1.10, 0.75, 0.75,
    0.38, 0.62, 0.62, 0.62,
    0.38, 0.62, 0.62, 0.62,
    0.36, 0.68, 0.85, 0.40
  )

  ft <- flextable::flextable(disp_tb) %>%
    flextable::set_header_labels(
      Category           = "Category",
      Disorder           = "Disorder",
      Severity           = "Severity",
      Population         = "Population",
      Aus_Total          = "n",
      Aus_CE_Str         = "CE",
      Aus_Not_CE_Str     = "Not CE",
      Aus_Unc_Str        = "Unc.",
      Intl_Total         = "n",
      Intl_CE_Str        = "CE",
      Intl_Not_CE_Str    = "Not CE",
      Intl_Unc_Str       = "Unc.",
      Eff_Total          = "n",
      Effective_Overall  = "Effective",
      Variation_Features = "Variation by Feature",
      Nominated          = "Nom."
    ) %>%
    flextable::add_header_row(
      values    = c("Stratum", "Australia (HQ CE)", "International (HQ CE)", "Effectiveness & Nom."),
      colwidths = c(4L, 4L, 4L, 4L)
    ) %>%
    flextable::theme_box() %>%
    flextable::bg(part = "header", bg = header_bg_1L) %>%
    flextable::color(part = "header", color = "#FFFFFF") %>%
    flextable::bold(part = "header") %>%
    flextable::align(j = c(5L:14L, 16L), align = "center", part = "all") %>%
    flextable::align(j = c(1L:4L, 15L), align = "left", part = "body") %>%
    flextable::valign(valign = "top", part = "body") %>%
    flextable::set_table_properties(layout = "fixed")

  for (j in seq_along(col_widths_dbl)) {
    ft <- flextable::width(ft, j = j, width = col_widths_dbl[j])
  }

  # Descriptor row shading for strata already assessed in Australia
  aus_done_idx <- which(dplyr::coalesce(as.logical(sub_tb[["Aus_Already_Assessed"]]), FALSE))
  if (length(aus_done_idx) > 0L) {
    ft <- ft %>%
      flextable::bg(i = aus_done_idx, j = 1L:4L, bg = "#E2E8F0") %>%
      flextable::color(i = aus_done_idx, j = 1L:4L, color = "#475569")
  }

  update_ft_cell_style <- function(ft_obj, idx_int, col_1L_int, bg_hex_1L, fg_hex_1L) {
    if (length(idx_int) == 0L) return(ft_obj)
    ft_obj %>%
      flextable::bg(i = idx_int, j = col_1L_int, bg = bg_hex_1L) %>%
      flextable::color(i = idx_int, j = col_1L_int, color = fg_hex_1L)
  }

  ft <- update_ft_cell_style(ft, which(dplyr::coalesce(sub_tb[["Aus_CE_N"]],      0L) > 0L), 6L,  "#D1FAE5", "#065F46")
  ft <- update_ft_cell_style(ft, which(dplyr::coalesce(sub_tb[["Aus_Not_CE_N"]],  0L) > 0L), 7L,  "#FEE2E2", "#991B1B")
  ft <- update_ft_cell_style(ft, which(dplyr::coalesce(sub_tb[["Aus_Unc_N"]],     0L) > 0L), 8L,  "#FEF3C7", "#92400E")
  ft <- update_ft_cell_style(ft, which(dplyr::coalesce(sub_tb[["Intl_CE_N"]],     0L) > 0L), 10L, "#D1FAE5", "#065F46")
  ft <- update_ft_cell_style(ft, which(dplyr::coalesce(sub_tb[["Intl_Not_CE_N"]], 0L) > 0L), 11L, "#FEE2E2", "#991B1B")
  ft <- update_ft_cell_style(ft, which(dplyr::coalesce(sub_tb[["Intl_Unc_N"]],    0L) > 0L), 12L, "#FEF3C7", "#92400E")

  eff_chr <- stringr::str_squish(dplyr::coalesce(as.character(sub_tb[["Effective_Overall"]]), "\u2014"))
  ft <- update_ft_cell_style(ft, which(eff_chr == "Yes"),               14L, "#D1FAE5", "#065F46")
  ft <- update_ft_cell_style(ft, which(eff_chr == "No"),                14L, "#FEE2E2", "#991B1B")
  ft <- update_ft_cell_style(ft, which(eff_chr == "Uncertain"),         14L, "#FEF3C7", "#92400E")
  ft <- update_ft_cell_style(ft, which(eff_chr == "Varies by feature"), 14L, "#E0E7FF", "#3730A3")
  if (!is.null(font_1L) && nzchar(font_1L)) {
    ft <- flextable::font(ft, fontname = font_1L, part = "all")
  }
  if (!is.null(font_size_dbl) && is.finite(font_size_dbl)) {
    ft <- flextable::fontsize(ft, size = font_size_dbl, part = "body")
    ft <- flextable::fontsize(ft, size = font_size_dbl, part = "header")
  }
  max_w_dbl <- 10.72
  cur_w_dbl <- as.numeric(flextable::flextable_dim(ft)[["widths"]])
  if (length(cur_w_dbl) == 1L && is.finite(cur_w_dbl) && cur_w_dbl > max_w_dbl) {
    col_w_dbl <- ft[["body"]][["colwidths"]]
    ft <- flextable::width(ft, width = col_w_dbl * (max_w_dbl / sum(col_w_dbl)))
  }
  ft <- flextable::set_table_properties(ft, layout = "fixed")
  ft
}

#' Build Joined Master and Study Metadata Catalogue
#'
#' Joins harmonised Stage 3 evaluations with study-level currency, price-year, and conversion metadata.
#'
#' @param pipe_res_ls Named list returned by `make_he_pipeline_results_ls()`.
#'
#' @return Tibble combining harmonised results with study conversion metadata.
#' @export
make_joined_catalogue_tb <- function(pipe_res_ls) {
  mci_tb  <- pipe_res_ls$stage4_ls$master_ci_tb
  meta_tb <- pipe_res_ls$stage3_ls$study_meta_tb

  meta_slim_tb <- meta_tb %>%
    dplyr::select(dplyr::any_of(c("Paper_id", "Author_Year", "Country", "Source_Currency", "Study_Quality", "Quality_Tier"))) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)

  joined_tb <- dplyr::left_join(
    mci_tb,
    meta_slim_tb,
    by = "Paper_id",
    suffix = c("", "_meta")
  )

  # Coalesce duplicate/suffixed columns cleanly and drop duplicate column names
  for (base_nm_1L_chr in intersect(c("Author_Year", "Country", "Source_Currency"), names(joined_tb))) {
    meta_col_1L_chr <- paste0(base_nm_1L_chr, "_meta")
    if (meta_col_1L_chr %in% names(joined_tb)) {
      joined_tb[[base_nm_1L_chr]] <- dplyr::coalesce(
        as.character(joined_tb[[base_nm_1L_chr]]),
        as.character(joined_tb[[meta_col_1L_chr]])
      )
      joined_tb[[meta_col_1L_chr]] <- NULL
    }
  }

  # Remove any exact duplicate column names if present
  joined_tb[, !duplicated(names(joined_tb)), drop = FALSE]
}

#' Make responsive KPI card strip HTML
#' @param cards_ls List of card lists, each with `label`, `value`, optional `sub`, and optional `tone`
#'   (`"neutral"`, `"good"`, `"warn"`, `"alert"`, `"info"`).
#' @return `htmltools::tags$div` KPI grid.
#' @export
make_kpi_cards_html <- function(cards_ls) {
  if (is.null(cards_ls) || length(cards_ls) == 0L) return(htmltools::tagList())
  card_tags <- lapply(cards_ls, function(cd) {
    tone_1L <- if (!is.null(cd[["tone"]]) && nzchar(cd[["tone"]])) cd[["tone"]] else "info"
    sub_tag <- if (!is.null(cd[["sub"]]) && nzchar(cd[["sub"]])) {
      htmltools::tags[["div"]](class = "vr-kpi-sub", as.character(cd[["sub"]]))
    } else {
      NULL
    }
    htmltools::tags[["div"]](
      class = paste("vr-kpi-card", paste0("tone-", tone_1L)),
      htmltools::tags[["div"]](class = "vr-kpi-label", as.character(cd[["label"]])),
      htmltools::tags[["div"]](class = "vr-kpi-val",   as.character(cd[["value"]])),
      sub_tag
    )
  })
  htmltools::tags[["div"]](class = "vr-kpi-grid", card_tags)
}

#' Generate Landscape Word Reference Document
#'
#' Creates a minimal landscape-oriented `.docx` reference template for wide-table R Markdown rendering.
#'
#' @param ref_path_1L Scalar file path where the landscape reference `.docx` template will be saved.
#'
#' @return Invisibly returns the created reference `.docx` file path.
#' @export
make_landscape_ref_docx <- function(ref_path_1L) {
  landscape_sect <- officer::prop_section(
    page_size    = officer::page_size(width = 11.69, height = 8.27, orient = "landscape"),
    page_margins = officer::page_mar(top = 0.47, bottom = 0.47, left = 0.47, right = 0.47, header = 0.25, footer = 0.25, gutter = 0),
    type         = "nextPage"
  )
  doc <- officer::read_docx()
  doc <- officer::body_set_default_section(doc, value = landscape_sect)
  transform_strip_word_numpr(doc[["package_dir"]])
  print(doc, target = ref_path_1L)
  ref_path_1L
}

#' Build Country-Year Macroeconomic Price and PPP Index Table
#'
#' Downloads and harmonises World Bank WDI (GDP deflator, general CPI, GDP PPP) and OECD Health CPI/PPP series.
#'
#' @param start_year_int Integer scalar specifying the starting calendar year for World Bank and OECD macro series.
#' @param end_year_int Integer scalar specifying the final calendar year to retrieve from World Bank and OECD series.
#' @param cache_path_chr Optional scalar file path for reading or saving cached macroeconomic index data.
#' @param refresh_cache_lgl Logical scalar; whether to bypass any cached macroeconomic `.rds` file and re-query APIs.
#' @param custom_health_overrides_tb Optional tibble of custom country-year health price index or PPP overrides.
#' @param use_gdp_deflator_for_general_lgl Logical scalar; whether to prefer the World Bank GDP deflator over general CPI for general inflation adjustments.
#'
#' @return Tibble of country-year general and health price indices and PPP conversion factors.
#' @export
make_macro_index_tb <- function(
    start_year_int = 1990L,
    end_year_int = as.integer(format(Sys.Date(), "%Y")),
    cache_path_chr = NULL,
    refresh_cache_lgl = FALSE,
    custom_health_overrides_tb = NULL,
    use_gdp_deflator_for_general_lgl = TRUE
) {
  if (!is.null(cache_path_chr) && file.exists(cache_path_chr) && !isTRUE(refresh_cache_lgl)) {
    message("Loading cached macro_index_tb from: ", cache_path_chr)
    return(readRDS(cache_path_chr))
  }

  if (!requireNamespace("WDI", quietly = TRUE)) {
    stop("Package 'WDI' is required. Install with install.packages('WDI').")
  }

  # 1. World Bank WDI bulk pull: General GDP Deflator, General CPI, and GDP PPP
  message("Pulling World Bank WDI (GDP Deflator, General CPI, GDP PPP)...")
  wdi_raw_tb <- WDI::WDI(
    country   = "all",
    indicator = c(
      WB_GDP_Deflator = "NY.GDP.DEFL.ZS",
      WB_General_CPI  = "FP.CPI.TOTL",
      WB_General_PPP  = "PA.NUS.PPP"
    ),
    start = start_year_int,
    end   = end_year_int,
    extra = TRUE
  ) %>%
    tibble::as_tibble() %>%
    dplyr::filter(!is.na(.data$iso3c), nzchar(.data$iso3c), .data$region != "Aggregates") %>%
    dplyr::mutate(
      ISO3                 = as.character(.data$iso3c),
      Country              = as.character(.data$country),
      Year                 = as.integer(.data$year),
      General_Price_Index  = if (isTRUE(use_gdp_deflator_for_general_lgl)) {
        dplyr::coalesce(as.numeric(.data$WB_GDP_Deflator), as.numeric(.data$WB_General_CPI))
      } else {
        dplyr::coalesce(as.numeric(.data$WB_General_CPI), as.numeric(.data$WB_GDP_Deflator))
      },
      General_Price_Source = dplyr::case_when(
        isTRUE(use_gdp_deflator_for_general_lgl) & !is.na(.data$WB_GDP_Deflator) ~ "WDI_GDP_Deflator",
        !is.na(.data$WB_General_CPI) ~ "WDI_General_CPI",
        !is.na(.data$WB_GDP_Deflator) ~ "WDI_GDP_Deflator",
        TRUE ~ NA_character_
      ),
      General_PPP          = as.numeric(.data$WB_General_PPP),
      General_PPP_Source   = dplyr::if_else(!is.na(.data$WB_General_PPP), "WDI_GDP_PPP", NA_character_)
    ) %>%
    dplyr::select(
      "ISO3", "Country", "Year",
      "General_Price_Index", "General_Price_Source",
      "General_PPP", "General_PPP_Source",
      "WB_GDP_Deflator", "WB_General_CPI"
    )

  # Map ISO3 -> Currency_Code (canonical table + extended HEOR countries + countrycode fallback)
  canon_iso_tb <- dplyr::distinct(get_canonical_country_curr_tb(), .data$ISO3, .data$Currency_Code)
  extra_iso_map <- c(
    CYP = "EUR", EST = "EUR", HRV = "EUR", LTU = "EUR", LUX = "EUR",
    LVA = "EUR", MLT = "EUR", SVK = "EUR", SVN = "EUR", POL = "PLN",
    CZE = "CZK", HUN = "HUF", ISL = "ISK", TUR = "TRY", ISR = "ILS",
    TWN = "TWD", IND = "INR", THA = "THB", MYS = "MYR", IDN = "IDR",
    PHL = "PHP", VNM = "VND", ZAF = "ZAR", BRA = "BRL", MEX = "MXN",
    CHL = "CLP", COL = "COP", CRI = "CRC", ARG = "ARS", PER = "PEN"
  )
  iso3_curr_map <- c(
    stats::setNames(canon_iso_tb$Currency_Code, canon_iso_tb$ISO3),
    extra_iso_map[!names(extra_iso_map) %in% canon_iso_tb$ISO3]
  )

  # 2. OECD SDMX 3.0 bulk pull: Health CPI (COICOP CP06, annual index)
  oecd_hcpi_url <- sprintf(
    "https://sdmx.oecd.org/public/rest/data/OECD.SDD.TPS,DSD_PRICES@DF_PRICES_ALL,1.0/.A.N+HICP.CPI.IX.CP06.N._Z?startPeriod=%d&endPeriod=%d&dimensionAtObservation=AllDimensions&format=csvfilewithlabels",
    start_year_int, end_year_int
  )

  oecd_hcpi_tb <- tryCatch({
    message("Pulling OECD Health CPI (COICOP CP06)...")
    raw_hcpi <- readr::read_csv(oecd_hcpi_url, show_col_types = FALSE)
    raw_hcpi %>%
      dplyr::transmute(
        ISO3        = as.character(.data$REF_AREA),
        Year        = suppressWarnings(as.integer(.data$TIME_PERIOD)),
        Methodology = as.character(.data$METHODOLOGY),
        Val         = suppressWarnings(as.numeric(.data$OBS_VALUE))
      ) %>%
      dplyr::filter(!is.na(.data$Val), !is.na(.data$Year)) %>%
      dplyr::mutate(.prio = dplyr::if_else(.data$Methodology == "N", 1L, 2L)) %>%
      dplyr::arrange(.data$ISO3, .data$Year, .data$.prio) %>%
      dplyr::group_by(.data$ISO3, .data$Year) %>%
      dplyr::slice(1L) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        ISO3                = .data$ISO3,
        Year                = .data$Year,
        Health_Price_Index  = .data$Val,
        Health_Price_Source = paste0("OECD_CP06_", .data$Methodology)
      )
  }, error = function(e) {
    warning("OECD Health CPI download failed (continuing with WDI fallback): ", conditionMessage(e))
    tibble::tibble(ISO3 = character(), Year = integer(), Health_Price_Index = numeric(), Health_Price_Source = character())
  })

  # 3. OECD SDMX 3.0 bulk pull: Health PPP (A0106, national currency per USD, base USA)
  oecd_hppp_url <- sprintf(
    "https://sdmx.oecd.org/public/rest/data/OECD.SDD.TPS,DSD_PPP@DF_PPP/.A.PPP.A0106..USA?startPeriod=%d&endPeriod=%d&dimensionAtObservation=AllDimensions&format=csvfilewithlabels",
    max(2020L, start_year_int), end_year_int
  )

  oecd_hppp_tb <- tryCatch({
    message("Pulling OECD Health PPP (A0106, base USA)...")
    raw_hppp <- readr::read_csv(oecd_hppp_url, show_col_types = FALSE)
    raw_hppp %>%
      dplyr::transmute(
        ISO3              = as.character(.data$REF_AREA),
        Year              = suppressWarnings(as.integer(.data$TIME_PERIOD)),
        Health_PPP        = suppressWarnings(as.numeric(.data$OBS_VALUE)),
        Health_PPP_Source = "OECD_Health_PPP_A0106"
      ) %>%
      dplyr::filter(!is.na(.data$Health_PPP), !is.na(.data$Year)) %>%
      dplyr::distinct(.data$ISO3, .data$Year, .keep_all = TRUE)
  }, error = function(e) {
    warning("OECD Health PPP download failed (continuing with WDI GDP PPP fallback): ", conditionMessage(e))
    tibble::tibble(ISO3 = character(), Year = integer(), Health_PPP = numeric(), Health_PPP_Source = character())
  })

  # 4. Assemble unified macro_index_tb
  macro_tb <- wdi_raw_tb %>%
    dplyr::left_join(oecd_hcpi_tb, by = c("ISO3", "Year")) %>%
    dplyr::left_join(oecd_hppp_tb, by = c("ISO3", "Year")) %>%
    dplyr::mutate(
      Currency_Code = unname(iso3_curr_map[.data$ISO3])
    )

  if (requireNamespace("countrycode", quietly = TRUE)) {
    miss_curr <- is.na(macro_tb$Currency_Code)
    if (any(miss_curr)) {
      macro_tb$Currency_Code[miss_curr] <- suppressWarnings(
        countrycode::countrycode(macro_tb$ISO3[miss_curr], origin = "iso3c", destination = "iso4217c")
      )
    }
  }

  # 5. Apply optional custom jurisdiction overrides (e.g., AIHW Total Health Price Index, UK PSSRU NHSCII)
  #    Expected columns in custom_health_overrides_tb: ISO3, Year, Health_Price_Index, Health_Price_Source
  #    (optional: Health_PPP, Health_PPP_Source)
  if (!is.null(custom_health_overrides_tb) && nrow(custom_health_overrides_tb) > 0L) {
    ovr_tb <- custom_health_overrides_tb %>%
      dplyr::mutate(
        ISO3 = stringr::str_to_upper(stringr::str_squish(as.character(.data$ISO3))),
        Year = as.integer(.data$Year)
      ) %>%
      dplyr::distinct(.data$ISO3, .data$Year, .keep_all = TRUE)

    macro_tb <- macro_tb %>%
      dplyr::left_join(
        ovr_tb %>% dplyr::rename_with(~ paste0(".ovr_", .x), -c("ISO3", "Year")),
        by = c("ISO3", "Year")
      )

    if (".ovr_Health_Price_Index" %in% names(macro_tb)) {
      has_ovr <- !is.na(macro_tb$.ovr_Health_Price_Index)
      macro_tb$Health_Price_Index[has_ovr] <- as.numeric(macro_tb$.ovr_Health_Price_Index[has_ovr])
      if (".ovr_Health_Price_Source" %in% names(macro_tb)) {
        macro_tb$Health_Price_Source[has_ovr] <- as.character(macro_tb$.ovr_Health_Price_Source[has_ovr])
      } else {
        macro_tb$Health_Price_Source[has_ovr] <- "Custom_Health_Override"
      }
    }
    if (".ovr_Health_PPP" %in% names(macro_tb)) {
      has_ovr_p <- !is.na(macro_tb$.ovr_Health_PPP)
      macro_tb$Health_PPP[has_ovr_p] <- as.numeric(macro_tb$.ovr_Health_PPP[has_ovr_p])
      if (".ovr_Health_PPP_Source" %in% names(macro_tb)) {
        macro_tb$Health_PPP_Source[has_ovr_p] <- as.character(macro_tb$.ovr_Health_PPP_Source[has_ovr_p])
      } else {
        macro_tb$Health_PPP_Source[has_ovr_p] <- "Custom_Health_PPP_Override"
      }
    }
    macro_tb <- dplyr::select(macro_tb, -dplyr::starts_with(".ovr_"))
  }

  macro_tb <- macro_tb %>%
    dplyr::select(
      "ISO3", "Country", "Currency_Code", "Year",
      "Health_Price_Index", "Health_Price_Source",
      "General_Price_Index", "General_Price_Source",
      "Health_PPP", "Health_PPP_Source",
      "General_PPP", "General_PPP_Source"
    ) %>%
    dplyr::arrange(.data$ISO3, .data$Year)

  if (!is.null(cache_path_chr)) {
    dir.create(dirname(cache_path_chr), recursive = TRUE, showWarnings = FALSE)
    saveRDS(macro_tb, cache_path_chr)
    message("Saved macro_index_tb snapshot to: ", cache_path_chr)
  }

  macro_tb
}

#' Build an exact manuscript-style Interventions x Delivery Settings table from the summary sheet
#' @param cohort_ls Cohort list containing `pipe_ls[["updated_inputs_ls"]][["summary"]]`.
#' @param non_clinical_lbl_1L Display label for `"Non-clinical"` (e.g. `"Community"` or `"Non-clinical"`).
#' @param interv_rename_chr Optional named character vector mapping raw summary labels to manuscript labels.
#' @param interv_order_chr Optional character vector fixing intervention display order.
#' @param setting_order_chr Display order for delivery settings beneath `"All settings"`.
#' @param blank_zero_1L_lgl Logical; render zero counts as `""` in `display_tb`.
#' @param repeat_interv_1L_lgl Logical; repeat intervention name on setting sub-rows.
#' @param include_grand_total_1L_lgl Logical; append an `"All interventions"` summary row.
#' @return Named list with `numeric_tb`, `display_tb`, `item_tb`, `totals_tb`, and `allocation_audit_tb`.
#' @export
make_manuscript_mirror_ls <- function(cohort_ls,
                                      non_clinical_lbl_1L        = "Community",
                                      interv_rename_chr          = NULL,
                                      interv_order_chr           = NULL,
                                      setting_order_chr          = c("Clinical", "Community", "Non-clinical",
                                                                     "Online", "Telehealth", "Mixed",
                                                                     "Check multi-setting allocation"),
                                      blank_zero_1L_lgl          = TRUE,
                                      repeat_interv_1L_lgl       = FALSE,
                                      include_grand_total_1L_lgl = FALSE) {
  pl     <- cohort_ls[["pipe_ls"]]
  sum_tb <- pl[["updated_inputs_ls"]][["summary"]]
  vc_tb  <- pl[["visual_compare_tb"]]
  if (!is.data.frame(sum_tb) || nrow(sum_tb) == 0L) stop("updated_inputs_ls[['summary']] is missing or empty.")

  pick_col <- function(cands, df = sum_tb) {
    hit <- intersect(cands, names(df))
    if (length(hit) > 0L) hit[1L] else NULL
  }
  num_col <- function(col_nm, df = sum_tb) {
    if (is.null(col_nm) || !(col_nm %in% names(df))) return(rep(0L, nrow(df)))
    v <- suppressWarnings(as.numeric(df[[col_nm]]))
    v[is.na(v)] <- 0
    as.integer(round(v))
  }

  id_col  <- pick_col(c("Paper_id", "paper_id"))
  iv_col  <- pick_col(c("Intervention type", "Intervention description code", "Intervention_Category"))
  st_col  <- pick_col(c("Settings", "Delivery Setting Code (ALL)", "Setting_Category"))
  n_col   <- pick_col(c("No. Intervention", "No. of interventions"))
  ce_col  <- pick_col(c("CE Classification", "CE_Code_Raw", "CE_Effective_Raw"))

  v_cols <- c(
    "Cost-effective"          = pick_col("No. CE intervention"),
    "Marginal cost-effective" = pick_col("No. Marginal CE Intervention"),
    "Not cost-effective"      = pick_col("No. Not CE intervention"),
    "Uncertain"               = pick_col("No. Uncertain CE intervention")
  )
  bucket_lvls <- names(v_cols)

  # Optional INTL pre-tabulated setting count columns
  sc_map <- c(
    "Clinical"     = pick_col("No. interventions w. clinical settings"),
    "Non-clinical" = pick_col("No. interventions w. non-clinical settings"),
    "Online"       = pick_col("No. interventions w. online settings"),
    "Telehealth"   = pick_col("No. interventions w. telehealth settings"),
    "Mixed"        = pick_col("No. interventions w. mixed settings")
  )
  has_sc_cols <- any(!is.na(sc_map)) && !is.null(unlist(sc_map))
  sc_mat <- if (has_sc_cols) {
    sapply(names(sc_map), function(nm) num_col(sc_map[[nm]]))
  } else {
    NULL
  }

  # Optional fallback CE text lookup from visual_compare_tb keyed by .summary_row_id
  vc_ce_by_row <- rep(NA_character_, nrow(sum_tb))
  if (is.data.frame(vc_tb) && ".summary_row_id" %in% names(vc_tb)) {
    vc_ce_col <- pick_col(c("CE Classification", "CE_Code_Raw", "CE_Effective_Raw"), df = vc_tb)
    if (!is.null(vc_ce_col)) {
      sr_i <- suppressWarnings(as.integer(vc_tb[[".summary_row_id"]]))
      for (r in seq_len(nrow(sum_tb))) {
        hits <- unique(trimws(dplyr::coalesce(as.character(vc_tb[[vc_ce_col]][which(sr_i == r)]), "")))
        hits <- hits[nzchar(hits)]
        if (length(hits) > 0L) vc_ce_by_row[r] <- hits[1L]
      }
    }
  }

  n_tot_v <- num_col(n_col)
  pid_v   <- if (!is.null(id_col)) as.character(sum_tb[[id_col]]) else as.character(seq_len(nrow(sum_tb)))
  iv_raw  <- if (!is.null(iv_col)) as.character(sum_tb[[iv_col]]) else rep("Not stated", nrow(sum_tb))
  iv_v    <- transform_interv_lbl_chr(iv_raw, rename_chr = interv_rename_chr)
  st_raw  <- if (!is.null(st_col)) as.character(sum_tb[[st_col]]) else rep("Not stated", nrow(sum_tb))
  ce_raw  <- if (!is.null(ce_col)) as.character(sum_tb[[ce_col]]) else vc_ce_by_row

  v_mat <- cbind(
    "Cost-effective"          = num_col(v_cols[["Cost-effective"]]),
    "Marginal cost-effective" = num_col(v_cols[["Marginal cost-effective"]]),
    "Not cost-effective"      = num_col(v_cols[["Not cost-effective"]]),
    "Uncertain"               = num_col(v_cols[["Uncertain"]])
  )

  item_list  <- list()
  audit_list <- list()

  for (r in seq_len(nrow(sum_tb))) {
    n_r   <- n_tot_v[r]
    vc_r  <- v_mat[r, ]
    v_sum <- sum(vc_r)
    if (n_r == 0L && v_sum == 0L) next

    v_vec <- rep(bucket_lvls, times = vc_r)
    if (length(v_vec) == 0L) next

    # 1. Check numbered setting entries "(1) ... (2) ..."
    st_parsed <- get_numbered_entries_chr(st_raw[r])
    if (length(st_parsed) > 0L) {
      st_vec_cand <- transform_setting_lbl_chr(unname(st_parsed), non_clinical_lbl_1L = non_clinical_lbl_1L)
    } else {
      st_vec_cand <- transform_setting_lbl_chr(st_raw[r], non_clinical_lbl_1L = non_clinical_lbl_1L)
    }

    # 2. Build exact setting vector if pre-tabulated INTL columns exist
    sc_vec_cand <- character(0)
    if (is.matrix(sc_mat)) {
      sc_r <- sc_mat[r, ]
      if (sum(sc_r) == v_sum) {
        sc_names <- ifelse(names(sc_r) == "Non-clinical", non_clinical_lbl_1L, names(sc_r))
        sc_vec_cand <- rep(sc_names, times = sc_r)
      }
    }

    # 3. Allocate verdicts to settings
    alloc_ok     <- TRUE
    alloc_method <- ""
    out_settings <- character(0)
    out_verdicts <- character(0)

    n_unique_ver_buckets <- sum(vc_r > 0L)

    if (length(st_vec_cand) == 1L && n_unique_ver_buckets >= 1L &&
        (length(sc_vec_cand) == 0L || length(unique(sc_vec_cand)) == 1L)) {
      # Single-setting row (covers ~98% of rows)
      out_settings <- rep(st_vec_cand[1L], length(v_vec))
      out_verdicts <- v_vec
      alloc_method <- "single_setting_exact"
    } else if (length(st_vec_cand) == v_sum && n_unique_ver_buckets == 1L) {
      # Multi-setting row with a single verdict bucket
      out_settings <- st_vec_cand
      out_verdicts <- v_vec
      alloc_method <- "single_verdict_exact"
    } else if (length(sc_vec_cand) == v_sum && length(unique(sc_vec_cand)) == 1L) {
      out_settings <- sc_vec_cand
      out_verdicts <- v_vec
      alloc_method <- "setting_cols_single_setting"
    } else if (length(sc_vec_cand) == v_sum && n_unique_ver_buckets == 1L) {
      out_settings <- sc_vec_cand
      out_verdicts <- v_vec
      alloc_method <- "setting_cols_single_verdict"
    } else if (length(st_vec_cand) == v_sum) {
      # Multi-setting + multi-verdict: pair numbered CE entries against numbered settings
      ce_try <- get_numbered_entries_chr(ce_raw[r])
      if (length(ce_try) == 0L && !is.na(vc_ce_by_row[r])) ce_try <- get_numbered_entries_chr(vc_ce_by_row[r])
      ver_cand <- if (length(ce_try) == v_sum) transform_ce_token_bucket_chr(unname(ce_try)) else character(0)
      ver_ok   <- length(ver_cand) == v_sum && !any(is.na(ver_cand)) &&
        identical(as.integer(table(factor(ver_cand, levels = bucket_lvls))), as.integer(vc_r))

      if (ver_ok) {
        out_settings <- st_vec_cand
        out_verdicts <- ver_cand
        alloc_method <- "exact_numbered_pair"
      } else {
        out_settings <- rep("Check multi-setting allocation", length(v_vec))
        out_verdicts <- v_vec
        alloc_method <- "UNRESOLVED_CHECK_SOURCE"
        alloc_ok     <- FALSE
      }
    } else {
      out_settings <- rep("Check multi-setting allocation", length(v_vec))
      out_verdicts <- v_vec
      alloc_method <- "UNRESOLVED_CHECK_SOURCE"
      alloc_ok     <- FALSE
    }

    item_list[[length(item_list) + 1L]] <- dplyr::tibble(
      summary_row_idx    = rep(r, length(out_verdicts)),
      Study_ID           = rep(pid_v[r], length(out_verdicts)),
      Intervention       = rep(iv_v[r], length(out_verdicts)),
      Delivery_Setting   = out_settings,
      Manuscript_Verdict = out_verdicts,
      Allocation_Method  = rep(alloc_method, length(out_verdicts))
    )

    if (!alloc_ok || n_r != v_sum) {
      audit_list[[length(audit_list) + 1L]] <- dplyr::tibble(
        summary_row_idx   = r,
        Study_ID          = pid_v[r],
        Intervention      = iv_v[r],
        No_Interv_Col     = n_r,
        Sum_Verdict_Cols  = v_sum,
        Setting_Raw       = gsub("\r\n|\r|\n", " | ", dplyr::coalesce(st_raw[r], "")),
        CE_Raw            = gsub("\r\n|\r|\n", " | ", dplyr::coalesce(ce_raw[r], "")),
        Allocation_Method = alloc_method
      )
    }
  }

  item_tb <- dplyr::bind_rows(item_list)
  allocation_audit_tb <- if (length(audit_list) > 0L) dplyr::bind_rows(audit_list) else dplyr::tibble()

  count_buckets <- function(df, grp_cols) {
    tmp <- df |>
      dplyr::mutate(.v_fct = factor(.data[["Manuscript_Verdict"]], levels = bucket_lvls)) |>
      dplyr::count(dplyr::across(dplyr::all_of(c(grp_cols, ".v_fct"))), name = "n")
    wide <- tidyr::pivot_wider(tmp, names_from = ".v_fct", values_from = "n", values_fill = 0L)
    for (b in bucket_lvls) if (!(b %in% names(wide))) wide[[b]] <- 0L
    wide |>
      dplyr::mutate(
        `Number of evaluations*` = .data[["Cost-effective"]] +
          .data[["Marginal cost-effective"]] +
          .data[["Not cost-effective"]] +
          .data[["Uncertain"]]
      ) |>
      dplyr::filter(.data[["Number of evaluations*"]] > 0L)
  }

  all_by_interv <- count_buckets(item_tb, "Intervention")
  if (!is.null(interv_order_chr) && length(interv_order_chr) > 0L) {
    i_rank <- match(tolower(all_by_interv[["Intervention"]]), tolower(interv_order_chr))
    i_ord  <- order(dplyr::coalesce(i_rank, 999L), -all_by_interv[["Number of evaluations*"]], all_by_interv[["Intervention"]])
  } else {
    i_ord <- order(-all_by_interv[["Number of evaluations*"]], all_by_interv[["Intervention"]])
  }
  ordered_intervs <- all_by_interv[["Intervention"]][i_ord]
  by_interv_sett  <- count_buckets(item_tb, c("Intervention", "Delivery_Setting"))

  blocks <- lapply(ordered_intervs, function(iv) {
    hdr <- dplyr::filter(all_by_interv, .data[["Intervention"]] == iv) |>
      dplyr::mutate(Delivery_Setting = "All settings", Is_Subtotal_lgl = TRUE)
    sub <- dplyr::filter(by_interv_sett, .data[["Intervention"]] == iv) |>
      dplyr::mutate(
        .s_rank = dplyr::coalesce(match(.data[["Delivery_Setting"]], setting_order_chr), 999L),
        Is_Subtotal_lgl = FALSE
      ) |>
      dplyr::arrange(.data[[".s_rank"]], .data[["Delivery_Setting"]]) |>
      dplyr::select(-".s_rank")
    dplyr::bind_rows(hdr, sub)
  })

  numeric_tb <- dplyr::bind_rows(blocks) |>
    dplyr::select(
      "Is_Subtotal_lgl",
      "Intervention",
      `Delivery settings` = "Delivery_Setting",
      "Number of evaluations*",
      dplyr::all_of(bucket_lvls)
    )

  if (isTRUE(include_grand_total_1L_lgl) && nrow(item_tb) > 0L) {
    gt_v   <- table(factor(item_tb[["Manuscript_Verdict"]], levels = bucket_lvls))
    gt_row <- dplyr::tibble(
      Is_Subtotal_lgl           = TRUE,
      Intervention              = "All interventions",
      `Delivery settings`       = "All settings",
      `Number of evaluations*`  = as.integer(sum(gt_v)),
      `Cost-effective`          = as.integer(gt_v[["Cost-effective"]]),
      `Marginal cost-effective` = as.integer(gt_v[["Marginal cost-effective"]]),
      `Not cost-effective`      = as.integer(gt_v[["Not cost-effective"]]),
      `Uncertain`               = as.integer(gt_v[["Uncertain"]])
    )
    numeric_tb <- dplyr::bind_rows(numeric_tb, gt_row)
  }

  fmt_cnt <- function(x) {
    out <- as.character(x)
    if (isTRUE(blank_zero_1L_lgl)) out[x == 0L] <- ""
    out
  }

  display_tb <- numeric_tb |>
    dplyr::mutate(
      Interventions = if (isTRUE(repeat_interv_1L_lgl)) {
        .data[["Intervention"]]
      } else {
        ifelse(.data[["Is_Subtotal_lgl"]], .data[["Intervention"]], "")
      },
      `Number of evaluations*`  = fmt_cnt(.data[["Number of evaluations*"]]),
      `Cost-effective`          = fmt_cnt(.data[["Cost-effective"]]),
      `Marginal cost-effective` = fmt_cnt(.data[["Marginal cost-effective"]]),
      `Not cost-effective`      = fmt_cnt(.data[["Not cost-effective"]]),
      `Uncertain`               = fmt_cnt(.data[["Uncertain"]])
    ) |>
    dplyr::select(
      "Interventions",
      "Delivery settings",
      "Number of evaluations*",
      dplyr::all_of(bucket_lvls)
    )

  totals_tb <- dplyr::tibble(
    Metric = c("Total evaluations", bucket_lvls),
    Summary_Sheet = c(sum(n_tot_v), as.integer(colSums(v_mat))),
    Mirror_Table  = c(
      nrow(item_tb),
      as.integer(table(factor(item_tb[["Manuscript_Verdict"]], levels = bucket_lvls)))
    )
  ) |>
    dplyr::mutate(Diff = .data[["Mirror_Table"]] - .data[["Summary_Sheet"]])

  list(
    numeric_tb          = numeric_tb,
    display_tb          = display_tb,
    item_tb             = item_tb,
    totals_tb           = totals_tb,
    allocation_audit_tb = allocation_audit_tb
  )
}

#' Make a row-level reconciliation bundle comparing the summary mirror against a pipeline tier
#' @description Joins per-study, per-summary-row evaluation counts and 4-bucket verdicts
#'   between a manuscript mirror bundle and a selected tier of the validation report table,
#'   reporting differences as pipeline count minus summary-mirror count.
#' @param ms_mirror_ls Output list returned by [make_manuscript_mirror_ls()] containing
#'   `item_tb`.
#' @param report_ls Output list returned by [make_cohort_report_ls()] containing `full_tb`.
#' @param tier_1L_chr Length-1 character pipeline tier to reconcile against the mirror;
#'   one of `"comp"` (default, 1 per Comparison), `"interv"` (1 per Intervention),
#'   `"priority"`, or `"all"`.
#' @param verdict_col_1L_chr Length-1 character verdict column in `full_tb` to bucket;
#'   either `"Reviewer Verdict"` (default) or `"Auto Verdict"`.
#' @return Named list with `row_cmp_tb` (full comparison tibble keyed by `summary_row_idx`
#'   and `Study_ID`), `diff_tb` (subset with any non-zero `Diff_*` column), `n_ms`,
#'   `n_tier`, and `n_diff_row`.
#' @export
make_manuscript_reconciliation_ls <- function(ms_mirror_ls,
                                              report_ls,
                                              tier_1L_chr        = c("comp", "interv", "priority", "all"),
                                              verdict_col_1L_chr = c("Reviewer Verdict", "Auto Verdict")) {
  tier_1L_chr        <- match.arg(tier_1L_chr)
  verdict_col_1L_chr <- match.arg(verdict_col_1L_chr)

  ft <- report_ls[["full_tb"]]
  wk <- switch(
    tier_1L_chr,
    comp     = dplyr::filter(ft, .data[["Primary (1/Comp)"]] == "Yes"),
    interv   = dplyr::filter(ft, .data[["Primary (1/Interv)"]] == "Yes"),
    priority = dplyr::filter(ft, .data[["In Priority Set"]] == "Yes"),
    all      = ft
  )

  rep_rows <- wk |>
    dplyr::mutate(
      summary_row_idx = get_summary_row_idx_int(.data[["Sheet Row"]]),
      Study_ID        = as.character(.data[["Study ID"]]),
      v_raw           = trimws(dplyr::coalesce(as.character(.data[[verdict_col_1L_chr]]), "")),
      verdict_bkt     = dplyr::case_when(
        .data[["v_raw"]] == "CE"            ~ "Cost-effective",
        .data[["v_raw"]] == "Marginally CE" ~ "Marginal cost-effective",
        .data[["v_raw"]] == "Not CE"        ~ "Not cost-effective",
        TRUE                                ~ "Uncertain"
      )
    ) |>
    dplyr::group_by(.data[["summary_row_idx"]], .data[["Study_ID"]]) |>
    dplyr::summarise(
      Tier_n    = dplyr::n(),
      Tier_CE   = sum(.data[["verdict_bkt"]] == "Cost-effective"),
      Tier_Marg = sum(.data[["verdict_bkt"]] == "Marginal cost-effective"),
      Tier_Not  = sum(.data[["verdict_bkt"]] == "Not cost-effective"),
      Tier_Unc  = sum(.data[["verdict_bkt"]] == "Uncertain"),
      .groups   = "drop"
    )

  ms_rows <- ms_mirror_ls[["item_tb"]] |>
    dplyr::group_by(.data[["summary_row_idx"]], .data[["Study_ID"]]) |>
    dplyr::summarise(
      Intervention = dplyr::first(.data[["Intervention"]]),
      MS_n         = dplyr::n(),
      MS_CE        = sum(.data[["Manuscript_Verdict"]] == "Cost-effective"),
      MS_Marg      = sum(.data[["Manuscript_Verdict"]] == "Marginal cost-effective"),
      MS_Not       = sum(.data[["Manuscript_Verdict"]] == "Not cost-effective"),
      MS_Unc       = sum(.data[["Manuscript_Verdict"]] == "Uncertain"),
      .groups      = "drop"
    )

  row_cmp_tb <- dplyr::full_join(ms_rows, rep_rows, by = c("summary_row_idx", "Study_ID")) |>
    dplyr::mutate(
      dplyr::across(
        c("MS_n", "MS_CE", "MS_Marg", "MS_Not", "MS_Unc",
          "Tier_n", "Tier_CE", "Tier_Marg", "Tier_Not", "Tier_Unc"),
        function(x) dplyr::coalesce(as.integer(x), 0L)
      ),
      Diff_n    = .data[["Tier_n"]]    - .data[["MS_n"]],
      Diff_CE   = .data[["Tier_CE"]]   - .data[["MS_CE"]],
      Diff_Marg = .data[["Tier_Marg"]] - .data[["MS_Marg"]],
      Diff_Not  = .data[["Tier_Not"]]  - .data[["MS_Not"]],
      Diff_Unc  = .data[["Tier_Unc"]]  - .data[["MS_Unc"]]
    ) |>
    dplyr::arrange(.data[["summary_row_idx"]])

  diff_tb <- dplyr::filter(
    row_cmp_tb,
    .data[["Diff_n"]] != 0L | .data[["Diff_CE"]] != 0L | .data[["Diff_Marg"]] != 0L |
      .data[["Diff_Not"]] != 0L | .data[["Diff_Unc"]] != 0L
  )

  list(
    row_cmp_tb = row_cmp_tb,
    diff_tb    = diff_tb,
    n_ms       = sum(row_cmp_tb[["MS_n"]]),
    n_tier     = sum(row_cmp_tb[["Tier_n"]]),
    n_diff_row = nrow(diff_tb)
  )
}

#' Compare a live make_manuscript_mirror_ls() table against a reviewer-built manuscript snapshot
#' @param ms_mirror_ls Output list from `make_manuscript_mirror_ls()`.
#' @param snapshot_tb Data frame of leaf rows with columns `Intervention`, `Delivery_Setting`,
#'   `MS_n`, `MS_CE`, `MS_Marg`, `MS_Not`, `MS_Unc` (optional `Starred_lgl` auto-detected if `*` present).
#' @return Named list with `cell_cmp_tb`, `diff_tb`, `totals_tb`, and `n_diff_cells`.
#' @export
make_manuscript_snapshot_ls <- function(ms_mirror_ls, snapshot_tb) {
  num_tb <- ms_mirror_ls[["numeric_tb"]]
  if (!is.data.frame(num_tb) || nrow(num_tb) == 0L) stop("ms_mirror_ls[['numeric_tb']] is missing or empty.")
  if (!is.data.frame(snapshot_tb) || nrow(snapshot_tb) == 0L) stop("snapshot_tb is missing or empty.")

  norm_key <- function(x) {
    out <- gsub("\\s+", " ", trimws(dplyr::coalesce(as.character(x), "")))
    tolower(sub("\\*+\\z", "", out, perl = TRUE))
  }

  mirror_leaf <- num_tb |>
    dplyr::filter(!.data[["Is_Subtotal_lgl"]]) |>
    dplyr::mutate(
      row_ord = dplyr::row_number(),
      iv_key  = norm_key(.data[["Intervention"]]),
      st_key  = norm_key(.data[["Delivery settings"]])
    ) |>
    dplyr::transmute(
      row_ord, iv_key, st_key,
      Intervention     = as.character(.data[["Intervention"]]),
      Delivery_Setting = as.character(.data[["Delivery settings"]]),
      Sum_n    = as.integer(.data[["Number of evaluations*"]]),
      Sum_CE   = as.integer(.data[["Cost-effective"]]),
      Sum_Marg = as.integer(.data[["Marginal cost-effective"]]),
      Sum_Not  = as.integer(.data[["Not cost-effective"]]),
      Sum_Unc  = as.integer(.data[["Uncertain"]])
    )

  snap_leaf <- snapshot_tb |>
    dplyr::mutate(
      iv_key      = norm_key(.data[["Intervention"]]),
      st_key      = norm_key(.data[["Delivery_Setting"]]),
      Starred_lgl = grepl("\\*\\z", trimws(as.character(.data[["Delivery_Setting"]])), perl = TRUE)
    ) |>
    dplyr::transmute(
      iv_key, st_key,
      Snap_Intervention = as.character(.data[["Intervention"]]),
      Snap_Setting      = sub("\\*+\\z", "", trimws(as.character(.data[["Delivery_Setting"]])), perl = TRUE),
      Starred_lgl,
      MS_n    = as.integer(dplyr::coalesce(.data[["MS_n"]], 0L)),
      MS_CE   = as.integer(dplyr::coalesce(.data[["MS_CE"]], 0L)),
      MS_Marg = as.integer(dplyr::coalesce(.data[["MS_Marg"]], 0L)),
      MS_Not  = as.integer(dplyr::coalesce(.data[["MS_Not"]], 0L)),
      MS_Unc  = as.integer(dplyr::coalesce(.data[["MS_Unc"]], 0L))
    )

  cell_cmp_tb <- dplyr::full_join(mirror_leaf, snap_leaf, by = c("iv_key", "st_key")) |>
    dplyr::arrange(dplyr::coalesce(.data[["row_ord"]], 9999L), .data[["iv_key"]], .data[["st_key"]]) |>
    dplyr::transmute(
      Intervention     = dplyr::coalesce(.data[["Intervention"]], .data[["Snap_Intervention"]]),
      Delivery_Setting = dplyr::coalesce(.data[["Delivery_Setting"]], .data[["Snap_Setting"]]),
      Starred_lgl      = dplyr::coalesce(.data[["Starred_lgl"]], FALSE),
      Sum_n    = dplyr::coalesce(.data[["Sum_n"]], 0L),
      MS_n     = dplyr::coalesce(.data[["MS_n"]], 0L),
      Diff_n   = .data[["MS_n"]] - .data[["Sum_n"]],
      Sum_CE   = dplyr::coalesce(.data[["Sum_CE"]], 0L),
      MS_CE    = dplyr::coalesce(.data[["MS_CE"]], 0L),
      Diff_CE  = .data[["MS_CE"]] - .data[["Sum_CE"]],
      Sum_Marg = dplyr::coalesce(.data[["Sum_Marg"]], 0L),
      MS_Marg  = dplyr::coalesce(.data[["MS_Marg"]], 0L),
      Diff_Marg = .data[["MS_Marg"]] - .data[["Sum_Marg"]],
      Sum_Not  = dplyr::coalesce(.data[["Sum_Not"]], 0L),
      MS_Not   = dplyr::coalesce(.data[["MS_Not"]], 0L),
      Diff_Not = .data[["MS_Not"]] - .data[["Sum_Not"]],
      Sum_Unc  = dplyr::coalesce(.data[["Sum_Unc"]], 0L),
      MS_Unc   = dplyr::coalesce(.data[["MS_Unc"]], 0L),
      Diff_Unc = .data[["MS_Unc"]] - .data[["Sum_Unc"]]
    )

  diff_tb <- dplyr::filter(
    cell_cmp_tb,
    .data[["Diff_n"]] != 0L | .data[["Diff_CE"]] != 0L | .data[["Diff_Marg"]] != 0L |
      .data[["Diff_Not"]] != 0L | .data[["Diff_Unc"]] != 0L
  )

  totals_tb <- dplyr::tibble(
    Metric = c("Total evaluations", "Cost-effective", "Marginal cost-effective",
               "Not cost-effective", "Uncertain"),
    Summary_Mirror = c(sum(cell_cmp_tb[["Sum_n"]]), sum(cell_cmp_tb[["Sum_CE"]]),
                       sum(cell_cmp_tb[["Sum_Marg"]]), sum(cell_cmp_tb[["Sum_Not"]]),
                       sum(cell_cmp_tb[["Sum_Unc"]])),
    Manuscript_Snapshot = c(sum(cell_cmp_tb[["MS_n"]]), sum(cell_cmp_tb[["MS_CE"]]),
                            sum(cell_cmp_tb[["MS_Marg"]]), sum(cell_cmp_tb[["MS_Not"]]),
                            sum(cell_cmp_tb[["MS_Unc"]]))
  ) |>
    dplyr::mutate(Diff_MS_minus_Sum = .data[["Manuscript_Snapshot"]] - .data[["Summary_Mirror"]])

  list(
    cell_cmp_tb  = cell_cmp_tb,
    diff_tb      = diff_tb,
    totals_tb    = totals_tb,
    n_diff_cells = nrow(diff_tb)
  )
}

#' Make a classified watchlist from summary-sheet note, scope, and validity columns
#' @param summary_tb A tibble or data frame containing the reviewer `summary` sheet.
#' @param note_cols_chr Optional character vector of explicit column names to scan (auto-detected if `NULL`).
#' @return A named list with `notes_tb` (a tibble), `notes_summary_tb` (a tibble), and
#'   `validity_summary_1L_chr` (a length-1 character vector).
#' @export
make_manuscript_summary_notes_ls <- function(summary_tb, note_cols_chr = NULL) {
  empty_notes_tb <- dplyr::tibble(
    summary_row_idx = integer(0L),
    Study_ID        = character(0L),
    Intervention    = character(0L),
    Setting         = character(0L),
    Source_Col      = character(0L),
    Status          = character(0L),
    Text            = character(0L)
  )
  if (is.null(summary_tb) || !is.data.frame(summary_tb) || nrow(summary_tb) == 0L) {
    return(list(
      notes_tb                = empty_notes_tb,
      notes_summary_tb        = dplyr::tibble(Status = character(0L), Count = integer(0L)),
      validity_summary_1L_chr = NA_character_
    ))
  }

  col_names_chr        <- names(summary_tb)
  id_col_1L_chr        <- intersect(c("Paper_id", "paper_id", "Study_ID", "Study ID"), col_names_chr)[1L]
  intervention_col_1L_chr <- intersect(c("Intervention description code", "Intervention type", "Intervention"), col_names_chr)[1L]
  setting_col_1L_chr   <- intersect(c("Delivery Setting Code (ALL)", "Delivery setting", "Delivery Setting"), col_names_chr)[1L]

  study_ids_chr <- if (!is.na(id_col_1L_chr)) {
    as.character(summary_tb[[id_col_1L_chr]])
  } else {
    as.character(seq_len(nrow(summary_tb)))
  }
  interventions_chr <- if (!is.na(intervention_col_1L_chr)) {
    trimws(dplyr::coalesce(as.character(summary_tb[[intervention_col_1L_chr]]), ""))
  } else {
    rep("", nrow(summary_tb))
  }
  settings_chr <- if (!is.na(setting_col_1L_chr)) {
    trimws(gsub("\r\n|\r|\n", " | ", dplyr::coalesce(as.character(summary_tb[[setting_col_1L_chr]]), "")))
  } else {
    rep("", nrow(summary_tb))
  }

  make_note_status_chr <- function(text_chr) {
    dplyr::case_when(
      grepl("final decision:\\s*exclud|\\bexcluded\\b|wrong study design|not in scope", text_chr, ignore.case = TRUE) ~ "Exclusion / Scope",
      grepl("->\\s*checked|-->\\s*checked|already checked|confirmed\\b", text_chr, ignore.case = TRUE)                 ~ "Closed / Checked",
      grepl("double check|update time horizon|are we including|\\bunsure\\b|\\?\\s*$", text_chr, ignore.case = TRUE)  ~ "Open Action / Double-Check",
      grepl("changed from|reclassified", text_chr, ignore.case = TRUE)                                                 ~ "Verdict Revision",
      .default = "Other Note"
    )
  }

  validity_summary_1L_chr <- NA_character_
  rows_ls                 <- list()
  validity_col_1L_chr     <- col_names_chr[tolower(trimws(col_names_chr)) == "validity check"][1L]

  if (!is.na(validity_col_1L_chr)) {
    validity_chr  <- toupper(trimws(dplyr::coalesce(as.character(summary_tb[[validity_col_1L_chr]]), "")))
    n_true_1L_int <- as.integer(sum(validity_chr == "TRUE"))
    validity_summary_1L_chr <- sprintf("%d / %d TRUE", n_true_1L_int, length(validity_chr))
    bad_idx_int   <- which(validity_chr != "TRUE")
    if (length(bad_idx_int) > 0L) {
      rows_ls[[length(rows_ls) + 1L]] <- dplyr::tibble(
        summary_row_idx = as.integer(bad_idx_int),
        Study_ID        = study_ids_chr[bad_idx_int],
        Intervention    = interventions_chr[bad_idx_int],
        Setting         = settings_chr[bad_idx_int],
        Source_Col      = rep(validity_col_1L_chr, length(bad_idx_int)),
        Status          = rep("Open Action / Double-Check", length(bad_idx_int)),
        Text            = paste0("Validity check = ", ifelse(nzchar(validity_chr[bad_idx_int]), validity_chr[bad_idx_int], "(blank)"))
      )
    }
  }

  scan_cols_chr <- if (!is.null(note_cols_chr)) {
    intersect(note_cols_chr, col_names_chr)
  } else {
    candidate_cols_chr <- grep("note|comment|remark|decision|excl|planning framework", col_names_chr, ignore.case = TRUE, value = TRUE)
    candidate_cols_chr <- candidate_cols_chr[!grepl("^check sum", candidate_cols_chr, ignore.case = TRUE)]
    setdiff(candidate_cols_chr, if (!is.na(validity_col_1L_chr)) validity_col_1L_chr else character(0L))
  }

  for (col_nm_1L_chr in scan_cols_chr) {
    raw_chr           <- trimws(gsub("\r\n|\r|\n", " | ", dplyr::coalesce(as.character(summary_tb[[col_nm_1L_chr]]), "")))
    non_blank_idx_int <- which(nzchar(raw_chr))
    if (length(non_blank_idx_int) == 0L) next
    if (all(grepl("^[0-9.+-]+$", raw_chr[non_blank_idx_int]))) next

    if (grepl("planning framework", col_nm_1L_chr, ignore.case = TRUE)) {
      keep_idx_int <- non_blank_idx_int[grepl(
        "not in scope|wrong study design|\\bexcluded?\\b|\\bunsure\\b|medication.*scope",
        raw_chr[non_blank_idx_int],
        ignore.case = TRUE
      )]
    } else {
      keep_idx_int <- non_blank_idx_int
    }
    if (length(keep_idx_int) == 0L) next

    rows_ls[[length(rows_ls) + 1L]] <- dplyr::tibble(
      summary_row_idx = as.integer(keep_idx_int),
      Study_ID        = study_ids_chr[keep_idx_int],
      Intervention    = interventions_chr[keep_idx_int],
      Setting         = settings_chr[keep_idx_int],
      Source_Col      = rep(col_nm_1L_chr, length(keep_idx_int)),
      Status          = make_note_status_chr(raw_chr[keep_idx_int]),
      Text            = raw_chr[keep_idx_int]
    )
  }

  status_order_chr <- c(
    "Exclusion / Scope",
    "Open Action / Double-Check",
    "Verdict Revision",
    "Closed / Checked",
    "Other Note"
  )

  notes_tb <- if (length(rows_ls) == 0L) {
    empty_notes_tb
  } else {
    dplyr::bind_rows(rows_ls) |>
      dplyr::mutate(ord_int = match(.data[["Status"]], status_order_chr, nomatch = 99L)) |>
      dplyr::arrange(.data[["ord_int"]], .data[["summary_row_idx"]], .data[["Source_Col"]]) |>
      dplyr::select("summary_row_idx", "Study_ID", "Intervention", "Setting", "Source_Col", "Status", "Text")
  }

  notes_summary_tb <- if (nrow(notes_tb) == 0L) {
    dplyr::tibble(Status = character(0L), Count = integer(0L))
  } else {
    notes_tb |>
      dplyr::count(.data[["Status"]], name = "Count") |>
      dplyr::mutate(ord_int = match(.data[["Status"]], status_order_chr, nomatch = 99L)) |>
      dplyr::arrange(.data[["ord_int"]]) |>
      dplyr::select("Status", "Count")
  }

  list(
    notes_tb                = notes_tb,
    notes_summary_tb        = notes_summary_tb,
    validity_summary_1L_chr = validity_summary_1L_chr
  )
}

#' Make a publication-style HTML manuscript table from `make_manuscript_mirror_ls()` output
#' @param mirror_ls Output list returned by `make_manuscript_mirror_ls()`.
#' @param footnotes_chr Optional character vector of footnotes displayed beneath the table.
#' @return An `htmltools` tag list containing scoped styles, the formatted table, and optional footnotes.
#' @export
make_manuscript_table_html <- function(mirror_ls, footnotes_chr = NULL) {
  numeric_tb <- mirror_ls[["numeric_tb"]]
  if (is.null(numeric_tb) || !is.data.frame(numeric_tb) || nrow(numeric_tb) == 0L) {
    return(htmltools::tags[["div"]](class = "vr-callout", "No manuscript mirror table available."))
  }

  col_names_chr <- names(numeric_tb)
  n_col_1L_chr  <- intersect(c("Number of evaluations*", "Number of evaluations"), col_names_chr)[1L]
  metric_cols_chr <- c(
    n_col_1L_chr,
    "Cost-effective",
    "Marginal cost-effective",
    "Not cost-effective",
    "Uncertain"
  )
  metric_cols_chr <- metric_cols_chr[!is.na(metric_cols_chr) & metric_cols_chr %in% col_names_chr]

  format_cell_chr <- function(val_1L) {
    if (is.na(val_1L)) return("")
    num_1L <- suppressWarnings(as.numeric(val_1L))
    if (is.na(num_1L) || num_1L == 0) return("")
    format(as.integer(round(num_1L)), big.mark = ",", trim = TRUE)
  }

  interventions_chr <- dplyr::coalesce(as.character(numeric_tb[["Intervention"]]), "")
  settings_chr      <- dplyr::coalesce(as.character(numeric_tb[["Delivery settings"]]), "")
  subtotal_lgl      <- if ("Is_Subtotal_lgl" %in% col_names_chr) {
    dplyr::coalesce(as.logical(numeric_tb[["Is_Subtotal_lgl"]]), FALSE)
  } else {
    tolower(trimws(settings_chr)) == "all settings"
  }
  grand_total_lgl <- grepl("^(grand total|total|all interventions)", tolower(trimws(interventions_chr))) |
    grepl("^(grand total|all interventions)$", tolower(trimws(settings_chr)))

  n_rows_1L_int  <- nrow(numeric_tb)
  rle_ls         <- rle(interventions_chr)
  span_start_int <- cumsum(c(1L, utils::head(rle_ls[["lengths"]], -1L)))
  span_map_int   <- integer(n_rows_1L_int)
  span_map_int[span_start_int] <- as.integer(rle_ls[["lengths"]])

  css_1L_chr <- paste(
    ".vr-ms-wrap { overflow-x: auto; margin: 10px 0 14px 0; }",
    ".vr-ms-table { width: 100%; border-collapse: collapse; font-size: 13px; background: #ffffff; }",
    ".vr-ms-table thead th { background: #1e293b; color: #ffffff; font-weight: 600; padding: 8px 10px; text-align: left; border-bottom: 2px solid #0f172a; vertical-align: bottom; }",
    ".vr-ms-table thead th.vr-ms-num { text-align: right; }",
    ".vr-ms-table tbody td { padding: 6px 10px; border-bottom: 1px solid #e2e8f0; vertical-align: top; color: #1e293b; }",
    ".vr-ms-table tbody td.vr-ms-num { text-align: right; font-variant-numeric: tabular-nums; }",
    ".vr-ms-table tbody td.vr-ms-iv { font-weight: 600; background: #f8fafc; border-right: 1px solid #e2e8f0; min-width: 170px; }",
    ".vr-ms-table tbody tr.vr-ms-group-start td { border-top: 2px solid #cbd5e1; }",
    ".vr-ms-table tbody tr.vr-ms-sub td { font-weight: 700; background: #f1f5f9; }",
    ".vr-ms-table tbody tr.vr-ms-total td { font-weight: 700; background: #e2e8f0; border-top: 2px solid #334155; border-bottom: 2px solid #334155; }",
    ".vr-ms-footnotes { margin: 6px 0 12px 0; font-size: 12px; color: #475569; line-height: 1.45; }",
    ".vr-ms-footnotes p { margin: 2px 0; }",
    collapse = "\n"
  )

  header_cells_ls <- c(
    list(
      htmltools::tags[["th"]]("Interventions"),
      htmltools::tags[["th"]]("Delivery settings")
    ),
    lapply(metric_cols_chr, function(col_1L_chr) {
      htmltools::tags[["th"]](class = "vr-ms-num", col_1L_chr)
    })
  )

  body_rows_ls <- lapply(seq_len(n_rows_1L_int), function(idx_1L_int) {
    is_total_1L_lgl <- isTRUE(grand_total_lgl[idx_1L_int])
    is_sub_1L_lgl   <- isTRUE(subtotal_lgl[idx_1L_int]) && !is_total_1L_lgl
    is_start_1L_lgl <- span_map_int[idx_1L_int] > 0L && idx_1L_int > 1L && !is_total_1L_lgl

    row_cls_chr <- c(
      if (is_start_1L_lgl) "vr-ms-group-start",
      if (is_sub_1L_lgl)   "vr-ms-sub",
      if (is_total_1L_lgl) "vr-ms-total"
    )
    row_cls_1L_chr <- if (length(row_cls_chr) > 0L) paste(row_cls_chr, collapse = " ") else NULL

    cells_ls <- list()
    if (span_map_int[idx_1L_int] > 0L) {
      cells_ls[[1L]] <- htmltools::tags[["td"]](
        class   = if (is_total_1L_lgl) "vr-ms-iv vr-ms-total" else "vr-ms-iv",
        rowspan = as.character(span_map_int[idx_1L_int]),
        interventions_chr[idx_1L_int]
      )
    }
    cells_ls[[length(cells_ls) + 1L]] <- htmltools::tags[["td"]](settings_chr[idx_1L_int])

    for (col_1L_chr in metric_cols_chr) {
      cells_ls[[length(cells_ls) + 1L]] <- htmltools::tags[["td"]](
        class = "vr-ms-num",
        format_cell_chr(numeric_tb[[col_1L_chr]][idx_1L_int])
      )
    }

    htmltools::tags[["tr"]](class = row_cls_1L_chr, cells_ls)
  })

  footnotes_tag <- if (!is.null(footnotes_chr) && length(footnotes_chr) > 0L) {
    clean_notes_chr <- trimws(as.character(footnotes_chr))
    clean_notes_chr <- clean_notes_chr[nzchar(clean_notes_chr)]
    if (length(clean_notes_chr) > 0L) {
      htmltools::tags[["div"]](
        class = "vr-ms-footnotes",
        lapply(clean_notes_chr, function(note_1L_chr) htmltools::tags[["p"]](note_1L_chr))
      )
    } else {
      NULL
    }
  } else {
    NULL
  }

  htmltools::tagList(
    htmltools::tags[["style"]](htmltools::HTML(css_1L_chr)),
    htmltools::tags[["div"]](
      class = "vr-ms-wrap",
      htmltools::tags[["table"]](
        class = "vr-ms-table",
        htmltools::tags[["thead"]](htmltools::tags[["tr"]](header_cells_ls)),
        htmltools::tags[["tbody"]](body_rows_ls)
      )
    ),
    footnotes_tag
  )
}

#' Match Master Evaluations to Extended Cost or Outcome Bounds
#'
#' Scores and links Extended sheet cost or outcome point estimates and confidence intervals to master rows.
#'
#' @param m_tb Tibble of Stage 2 master evaluation rows to augment with matched Extended bounds.
#' @param ext_sub_tb Tibble of Extended sheet cost or outcome candidates prepared for matching.
#' @param is_outcome_lgl Logical scalar; `TRUE` when matching incremental outcomes, `FALSE` when matching incremental costs.
#' @param cost_priority_chr Scalar character string specifying cost selection priority (`"total_first"` or `"incremental_first"`).
#' @param tie_policy_chr Scalar character string specifying tie-breaking policy when multiple Extended candidates match equally (`"prefer_higher_score"` or `"flag_ambiguous"`).
#' @param metric_role_chr Scalar character string describing the metric role being matched (e.g., `"Cost"` or `"Outcome"`).
#' @param ontology_ls Named list of Stage 2 extraction and QA ontology rules created by `make_he_extraction_ontology_ls()`.
#'
#' @return Tibble of master rows augmented with matched Extended bounds and provenance columns.
#' @export
make_match_to_ext_bounds <- function(
    m_tb,
    ext_sub_tb,
    is_outcome_lgl = FALSE,
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
    metric_role_chr = NULL,
    ontology_ls = NULL
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  tie_policy_chr    <- match.arg(tie_policy_chr)

  if (is.null(metric_role_chr)) {
    metric_role_chr <- if (isTRUE(is_outcome_lgl)) "outcome" else "cost"
  } else {
    metric_role_chr <- match.arg(metric_role_chr, c("cost", "outcome", "ce"))
  }

  if (!".master_row_id" %in% names(m_tb)) {
    m_tb$.master_row_id <- seq_len(nrow(m_tb))
  }

  empty_match_tb <- tibble::tibble(
    .master_row_id             = m_tb$.master_row_id,
    Matched_Ext_Point_Estimate = NA_real_,
    Matched_Ext_Point_Status   = NA_character_,
    Matched_CI_Lower           = NA_real_,
    Matched_CI_Upper           = NA_real_,
    Matched_CI_Lower_Status    = NA_character_,
    Matched_CI_Upper_Status    = NA_character_,
    Matched_Ext_Intervention   = NA_character_,
    Matched_Ext_Source         = NA_character_,
    Matched_Ext_Currency       = NA_character_,
    Matched_Ext_Line           = NA_character_,
    Match_Score                = NA_integer_,
    Match_Confidence           = "Unmatched"
  )

  if (is.null(ext_sub_tb) || nrow(ext_sub_tb) == 0L || nrow(m_tb) == 0L) {
    return(empty_match_tb)
  }

  # 1. Defensive schema guards on ext_sub_tb (prevents case_when() missing-column errors)
  ext_work_tb <- tibble::as_tibble(ext_sub_tb)
  ext_num_cols <- c("Ext_Point_Estimate", "Ext_CI_Lower", "Ext_CI_Upper")
  ext_chr_cols <- c(
    "Ext_Metric_Text", "Ext_Perspective", "Ext_Time_Horizon",
    "Ext_Intervention", "Ext_Comparator", "Ext_Outcome_Measure",
    "Ext_CI_Lower_Status", "Ext_CI_Upper_Status",
    "Cost_Subtype", "CE_Subtype", "Ext_Currency"
  )
  for (col_nm in ext_num_cols) {
    if (!col_nm %in% names(ext_work_tb)) ext_work_tb[[col_nm]] <- NA_real_
  }
  for (col_nm in ext_chr_cols) {
    if (!col_nm %in% names(ext_work_tb)) ext_work_tb[[col_nm]] <- NA_character_
  }
  if (!"Ext_Point_Status" %in% names(ext_work_tb)) {
    ext_work_tb$Ext_Point_Status <- dplyr::if_else(
      !is.na(ext_work_tb$Ext_Point_Estimate), "Numeric", NA_character_
    )
  }
  if (!"Ext_Analysis_Type" %in% names(ext_work_tb)) {
    ext_work_tb$Ext_Analysis_Type <- "Base_Case"
  }
  if (!"Ext_Source" %in% names(ext_work_tb)) {
    ext_work_tb$Ext_Source <- "Extended"
  }

  ext_valid_tb <- ext_work_tb %>%
    dplyr::mutate(
      Paper_id           = as.character(.data$Paper_id),
      Ext_Point_Estimate = suppressWarnings(as.numeric(.data$Ext_Point_Estimate)),
      Ext_CI_Lower       = suppressWarnings(as.numeric(.data$Ext_CI_Lower)),
      Ext_CI_Upper       = suppressWarnings(as.numeric(.data$Ext_CI_Upper))
    ) %>%
    dplyr::filter(
      !is.na(.data$Ext_Point_Estimate) |
        !is.na(.data$Ext_Point_Status) |
        !is.na(.data$Ext_CI_Lower_Status) |
        !is.na(.data$Ext_CI_Upper_Status)
    )

  if (nrow(ext_valid_tb) == 0L) return(empty_match_tb)

  # Populate Ext_Currency from Ext_Metric_Text when not pre-computed upstream
  if (all(is.na(ext_valid_tb$Ext_Currency))) {
    ext_valid_tb$Ext_Currency <- get_currency_code(ext_valid_tb$Ext_Metric_Text)
  }

  ext_counts_tb <- ext_valid_tb %>%
    dplyr::count(.data$Paper_id, name = ".ext_n")

  # 2. Defensive schema guards on m_tb
  req_cols_chr <- c(
    "Perspective", "Time_Horizon",
    "Final_Intervention", "Final_Comparator",
    "Outcome_Measure", "Final_Result_Text",
    "Incremental_Cost", "Incremental_Outcome",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
    "Target_Ext_Intervention"
  )

  m_keys_tb <- m_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::select(".master_row_id", "Paper_id", dplyr::any_of(req_cols_chr))

  for (col_nm in req_cols_chr) {
    if (!col_nm %in% names(m_keys_tb)) m_keys_tb[[col_nm]] <- NA_character_
  }

  m_keys_tb <- m_keys_tb %>%
    dplyr::mutate(
      target_pt_num = if (metric_role_chr == "outcome") {
        suppressWarnings(as.numeric(.data$Incremental_Outcome))
      } else if (metric_role_chr == "ce") {
        suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value))
      } else {
        suppressWarnings(as.numeric(.data$Incremental_Cost))
      }
    )

  if (metric_role_chr == "outcome") {
    m_keys_tb <- m_keys_tb %>%
      dplyr::filter(!is.na(.data$Outcome_Measure) | !is.na(.data$target_pt_num))
  }

  if (nrow(m_keys_tb) == 0L) return(empty_match_tb)

  # 3. Externalizable ontology settings (stopwords & CE subtype regexes)
  stop_w_chr <- if (!is.null(ontology_ls) && !is.null(ontology_ls$matcher_stopwords_chr)) {
    ontology_ls$matcher_stopwords_chr
  } else {
    c(
      "group", "arm", "intervention", "comparator", "vs", "versus",
      "the", "and", "with", "for", "to", "a", "an", "of", "in", "tools"
    )
  }

  inmb_re_chr <- if (!is.null(ontology_ls) && !is.null(ontology_ls$ce_subtype_patterns_ls$INMB)) {
    ontology_ls$ce_subtype_patterns_ls$INMB
  } else {
    "\\b(?:i?nmb|i?nhb)\\b|net\\s+(?:monetary|health)\\s+benefit"
  }

  roi_re_chr <- if (!is.null(ontology_ls) && !is.null(ontology_ls$ce_subtype_patterns_ls$ROI)) {
    ontology_ls$ce_subtype_patterns_ls$ROI
  } else {
    "\\b(?:roi|bcr)\\b|return\\s+on\\s+investment|benefit[-\\s]cost\\s+ratio"
  }

  # 4. Internal normalization & safe string helpers
  clean_na_low <- function(x_chr) {
    dplyr::na_if(stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x_chr), ""))), "")
  }

  norm_horiz_vec <- function(x_chr) {
    h <- clean_na_low(x_chr) %>%
      stringr::str_replace_all("(\\d)\\s*[- ]?\\s*(?:years?|yrs?)\\b", "\\1-year") %>%
      stringr::str_replace_all("(\\d)\\s*[- ]?\\s*(?:months?|mths?|mos?)\\b", "\\1-month") %>%
      stringr::str_replace_all("(\\d)\\s*[- ]?\\s*(?:weeks?|wks?)\\b", "\\1-week") %>%
      stringr::str_replace_all("\\s+", "-")
    dplyr::case_when(
      h == "12-month" ~ "1-year",
      h == "24-month" ~ "2-year",
      h == "36-month" ~ "3-year",
      h == "60-month" ~ "5-year",
      TRUE ~ h
    )
  }

  safe_fixed_detect <- function(txt_chr, pat_chr) {
    out_lgl <- rep(FALSE, length(txt_chr))
    ok_lgl  <- !is.na(txt_chr) & !is.na(pat_chr) & nzchar(txt_chr) & nzchar(pat_chr)
    if (any(ok_lgl)) {
      out_lgl[ok_lgl] <- stringr::str_detect(
        txt_chr[ok_lgl],
        stringr::fixed(pat_chr[ok_lgl])
      )
    }
    out_lgl
  }

  calc_token_sim_vec <- function(a_chr, b_chr) {
    tx_ls <- get_shared_text_tokens(a_chr, stop_words_chr = stop_w_chr)
    ty_ls <- get_shared_text_tokens(b_chr, stop_words_chr = stop_w_chr)
    purrr::map2_dbl(tx_ls, ty_ls, function(tx, ty) {
      if (length(tx) == 0L || length(ty) == 0L) return(0)
      length(intersect(tx, ty)) / length(union(tx, ty))
    })
  }

  # 5. Candidate join, conflict rejection & composite scoring
  scored_tb <- m_keys_tb %>%
    dplyr::inner_join(ext_valid_tb, by = "Paper_id", relationship = "many-to-many") %>%
    dplyr::left_join(ext_counts_tb, by = "Paper_id") %>%
    dplyr::mutate(
      low_txt       = clean_na_low(.data$Ext_Metric_Text),
      res_subj_txt  = clean_na_low(stringr::str_remove(.data$Final_Result_Text, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\b.*$")),
      low_m_int     = clean_na_low(.data$Final_Intervention),
      low_m_comp    = clean_na_low(.data$Final_Comparator),
      low_ext_int   = clean_na_low(.data$Ext_Intervention),
      low_ext_comp  = clean_na_low(.data$Ext_Comparator),
      low_tgt_int   = clean_na_low(.data$Target_Ext_Intervention),
      low_m_horiz   = norm_horiz_vec(.data$Time_Horizon),
      low_ext_horiz = norm_horiz_vec(.data$Ext_Time_Horizon),
      low_m_meas    = clean_na_low(.data$Outcome_Measure),
      ce_st_low     = clean_na_low(.data$Cost_Effectiveness_Status),
      ext_pt_st_low = clean_na_low(.data$Ext_Point_Status),

      # Hard conflicts
      persp_conflict = !is.na(.data$Perspective) & !is.na(.data$Ext_Perspective) &
        stringr::str_to_lower(.data$Perspective) != stringr::str_to_lower(.data$Ext_Perspective),
      horiz_conflict = !is.na(.data$low_m_horiz) & !is.na(.data$low_ext_horiz) &
        .data$low_m_horiz != .data$low_ext_horiz,
      meas_conflict = metric_role_chr %in% c("outcome", "ce") &
        !is.na(.data$Outcome_Measure) & !is.na(.data$Ext_Outcome_Measure) &
        stringr::str_to_upper(.data$Outcome_Measure) != stringr::str_to_upper(.data$Ext_Outcome_Measure),

      m_ce_subtype = dplyr::case_when(
        stringr::str_detect(stringr::str_to_lower(dplyr::coalesce(.data$Final_Result_Text, "")), inmb_re_chr) ~ "INMB",
        stringr::str_detect(stringr::str_to_lower(dplyr::coalesce(.data$Final_Result_Text, "")), roi_re_chr)  ~ "ROI",
        TRUE ~ "ICER"
      ),
      ce_sub_conflict = metric_role_chr == "ce" & !is.na(.data$CE_Subtype) & .data$m_ce_subtype != .data$CE_Subtype,

      ce_pt_conflict = metric_role_chr == "ce" & (
        (!is.na(.data$target_pt_num) & !is.na(.data$Ext_Point_Estimate) &
           abs(.data$target_pt_num - .data$Ext_Point_Estimate) > pmax(5, 0.05 * abs(.data$target_pt_num))) |
          (!is.na(.data$ce_st_low) & !is.na(.data$ext_pt_st_low) &
             .data$ce_st_low %in% c("dominant", "dominated") &
             .data$ext_pt_st_low %in% c("dominant", "dominated") &
             .data$ce_st_low != .data$ext_pt_st_low) |
          (!is.na(.data$ce_st_low) & .data$ce_st_low %in% c("dominant", "dominated") & !is.na(.data$Ext_Point_Estimate)) |
          (!is.na(.data$target_pt_num) & !is.na(.data$ext_pt_st_low) & .data$ext_pt_st_low %in% c("dominant", "dominated")) |
          (!is.na(.data$target_pt_num) & !is.na(.data$Ext_CI_Lower) & !is.na(.data$Ext_CI_Upper) &
             (.data$target_pt_num < (.data$Ext_CI_Lower - 1e-6) | .data$target_pt_num > (.data$Ext_CI_Upper + 1e-6)))
      ),

      # Positive match signals
      ce_source_bonus = if (metric_role_chr == "ce") {
        dplyr::if_else(dplyr::coalesce(.data$Ext_Source, "") == "Summary", 3L, 0L)
      } else {
        0L
      },

      persp_match = !is.na(.data$Perspective) & !is.na(.data$Ext_Perspective) &
        stringr::str_to_lower(.data$Perspective) == stringr::str_to_lower(.data$Ext_Perspective),
      horiz_match = (!is.na(.data$low_m_horiz) & !is.na(.data$low_ext_horiz) &
                       .data$low_m_horiz == .data$low_ext_horiz) |
        safe_fixed_detect(.data$low_txt, .data$low_m_horiz),

      int_sim_direct = calc_token_sim_vec(.data$low_m_int, .data$low_ext_int),
      int_sim_res    = calc_token_sim_vec(.data$res_subj_txt, .data$low_ext_int),
      int_pts        = as.integer(round(5 * pmax(.data$int_sim_direct, .data$int_sim_res))),

      target_int_match = !is.na(.data$low_tgt_int) & !is.na(.data$low_ext_int) &
        .data$low_tgt_int == .data$low_ext_int,

      comp_sim = calc_token_sim_vec(.data$low_m_comp, .data$low_ext_comp),
      comp_pts = as.integer(round(2 * .data$comp_sim)),

      meas_match = metric_role_chr %in% c("outcome", "ce") & !is.na(.data$Outcome_Measure) & (
        (!is.na(.data$Ext_Outcome_Measure) &
           stringr::str_to_upper(.data$Outcome_Measure) == stringr::str_to_upper(.data$Ext_Outcome_Measure)) |
          safe_fixed_detect(.data$low_txt, .data$low_m_meas)
      ),

      pt_close = dplyr::case_when(
        !is.na(.data$target_pt_num) & !is.na(.data$Ext_Point_Estimate) ~
          abs(.data$target_pt_num - .data$Ext_Point_Estimate) <=
          pmax(if (metric_role_chr == "ce") 1 else 1e-4, 0.02 * abs(.data$target_pt_num)),
        metric_role_chr == "ce" & !is.na(.data$ce_st_low) & !is.na(.data$ext_pt_st_low) &
          .data$ce_st_low %in% c("dominant", "dominated") ~
          .data$ce_st_low == .data$ext_pt_st_low,
        TRUE ~ FALSE
      ),

      subtype_bonus = dplyr::case_when(
        metric_role_chr != "cost" ~ 0L,
        cost_priority_chr == "total_first"      & dplyr::coalesce(.data$Cost_Subtype, "") == "total"                  ~  2L,
        cost_priority_chr == "total_first"      & dplyr::coalesce(.data$Cost_Subtype, "") == "healthcare_utilisation" ~ -2L,
        cost_priority_chr == "healthcare_first" & dplyr::coalesce(.data$Cost_Subtype, "") == "healthcare_utilisation" ~  2L,
        cost_priority_chr == "healthcare_first" & dplyr::coalesce(.data$Cost_Subtype, "") == "total"                  ~ -2L,
        TRUE ~ 0L
      ),

      analysis_bonus = dplyr::if_else(
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Base_Case",
        3L,
        -4L
      ),

      ce_val_num = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      m_cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      m_out_num  = suppressWarnings(as.numeric(.data$Incremental_Outcome)),

      # Economic quadrant & ICER-ratio consistency bonus (Dominant: dC <= 0, dE > 0; Dominated: dC >= 0, dE <= 0)
      ce_consistent_bonus = dplyr::case_when(
        metric_role_chr == "cost" & !is.na(.data$Ext_Point_Estimate) &
          dplyr::coalesce(.data$ce_st_low, "") == "dominant" &
          (is.na(.data$m_out_num) | .data$m_out_num > 0) ~
          dplyr::if_else(.data$Ext_Point_Estimate <= 0, 2L, -2L),
        metric_role_chr == "cost" & !is.na(.data$Ext_Point_Estimate) &
          dplyr::coalesce(.data$ce_st_low, "") == "dominated" &
          (is.na(.data$m_out_num) | .data$m_out_num <= 0) ~
          dplyr::if_else(.data$Ext_Point_Estimate >= 0, 2L, -2L),
        metric_role_chr == "cost" & !is.na(.data$Ext_Point_Estimate) &
          !is.na(.data$ce_val_num) & .data$ce_val_num > 0 &
          !is.na(.data$m_out_num) & .data$m_out_num != 0 &
          abs((.data$Ext_Point_Estimate / .data$m_out_num) - .data$ce_val_num) <= 0.05 * .data$ce_val_num ~ 2L,
        metric_role_chr == "outcome" & !is.na(.data$Ext_Point_Estimate) &
          !is.na(.data$ce_val_num) & .data$ce_val_num > 0 &
          !is.na(.data$m_cost_num) & .data$Ext_Point_Estimate != 0 &
          abs((.data$m_cost_num / .data$Ext_Point_Estimate) - .data$ce_val_num) <= 0.05 * .data$ce_val_num ~ 2L,
        metric_role_chr == "ce" & !is.na(.data$Ext_Point_Estimate) &
          !is.na(.data$m_cost_num) & !is.na(.data$m_out_num) & .data$m_out_num != 0 &
          abs((.data$m_cost_num / .data$m_out_num) - .data$Ext_Point_Estimate) <= 0.05 * abs(.data$Ext_Point_Estimate) ~ 2L,
        TRUE ~ 0L
      ),

      has_ci_bonus = if (metric_role_chr == "ce") {
        4L * as.integer(!is.na(.data$Ext_CI_Lower_Status) | !is.na(.data$Ext_CI_Upper_Status))
      } else {
        as.integer(!is.na(.data$Ext_CI_Lower_Status) | !is.na(.data$Ext_CI_Upper_Status))
      },

      match_score = dplyr::if_else(
        .data$persp_conflict | .data$horiz_conflict | .data$meas_conflict | .data$ce_sub_conflict | .data$ce_pt_conflict,
        -999L,
        6L * as.integer(.data$pt_close) +
          4L * as.integer(.data$persp_match) +
          3L * as.integer(.data$horiz_match) +
          .data$int_pts +
          4L * as.integer(.data$target_int_match) +
          .data$comp_pts +
          3L * as.integer(.data$meas_match) +
          .data$subtype_bonus +
          .data$analysis_bonus +
          .data$ce_consistent_bonus +
          .data$has_ci_bonus +
          .data$ce_source_bonus +
          1L * as.integer(.data$.ext_n == 1L)
      ),

      value_sig = paste(
        round(dplyr::coalesce(.data$Ext_Point_Estimate, -999999999), 6),
        dplyr::coalesce(.data$Ext_Point_Status, "NA"),
        round(dplyr::coalesce(.data$Ext_CI_Lower, -999999999), 6),
        round(dplyr::coalesce(.data$Ext_CI_Upper, -999999999), 6),
        dplyr::coalesce(.data$Ext_CI_Lower_Status, "NA"),
        dplyr::coalesce(.data$Ext_CI_Upper_Status, "NA"),
        sep = "|"
      ),

      tag_prefix = dplyr::case_when(
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Sensitivity" & !is.na(.data$Ext_Intervention) ~
          paste0("[Sensitivity | ", .data$Ext_Intervention, "] "),
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Sensitivity" ~
          "[Sensitivity] ",
        !is.na(.data$Ext_Intervention) ~
          paste0("[", .data$Ext_Intervention, "] "),
        TRUE ~ ""
      ),

      formatted_line = paste0(.data$tag_prefix, .data$Ext_Metric_Text)
    ) %>%
    dplyr::filter(.data$match_score > 0L)

  if (nrow(scored_tb) == 0L) return(empty_match_tb)

  # 6. Select top candidate per Master row & resolve ties
  top_tb <- scored_tb %>%
    dplyr::group_by(.data$.master_row_id) %>%
    dplyr::filter(.data$match_score == max(.data$match_score)) %>%
    dplyr::summarise(
      n_distinct_top = dplyr::n_distinct(.data$value_sig),
      top_score      = .data$match_score[1L],
      first_pt       = .data$Ext_Point_Estimate[1L],
      first_pt_st    = .data$Ext_Point_Status[1L],
      first_lo       = .data$Ext_CI_Lower[1L],
      first_hi       = .data$Ext_CI_Upper[1L],
      first_lo_st    = .data$Ext_CI_Lower_Status[1L],
      first_hi_st    = .data$Ext_CI_Upper_Status[1L],
      first_ext_int  = .data$Ext_Intervention[1L],
      first_ext_src  = .data$Ext_Source[1L],
      first_ext_curr = .data$Ext_Currency[1L],
      first_line     = .data$formatted_line[1L],
      tied_lines     = paste(unique(.data$formatted_line), collapse = " || "),
      .groups        = "drop"
    ) %>%
    dplyr::mutate(
      is_tie       = .data$n_distinct_top > 1L,
      suppress_tie = .data$is_tie & (tie_policy_chr == "flag_and_leave_na"),
      Match_Confidence = dplyr::case_when(
        .data$is_tie ~ "Ambiguous_Tie",
        .data$top_score >= 10L ~ "High",
        .data$top_score >= 7L  ~ "Moderate",
        TRUE ~ "Low"
      ),
      Matched_Ext_Point_Estimate = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_pt),
      Matched_Ext_Point_Status   = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_pt_st),
      Matched_CI_Lower           = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_lo),
      Matched_CI_Upper           = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_hi),
      Matched_CI_Lower_Status    = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_lo_st),
      Matched_CI_Upper_Status    = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_hi_st),
      Matched_Ext_Intervention   = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_ext_int),
      Matched_Ext_Source         = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_ext_src),
      Matched_Ext_Currency       = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_ext_curr),
      Matched_Ext_Line           = dplyr::if_else(
        .data$is_tie,
        paste0("AMBIGUOUS_TIE: ", .data$tied_lines),
        .data$first_line
      ),
      Match_Score = .data$top_score
    ) %>%
    dplyr::select(
      ".master_row_id",
      "Matched_Ext_Point_Estimate",
      "Matched_Ext_Point_Status",
      "Matched_CI_Lower", "Matched_CI_Upper",
      "Matched_CI_Lower_Status", "Matched_CI_Upper_Status",
      "Matched_Ext_Intervention",
      "Matched_Ext_Source", "Matched_Ext_Currency",
      "Matched_Ext_Line", "Match_Score", "Match_Confidence"
    )

  m_tb %>%
    dplyr::select(".master_row_id") %>%
    dplyr::left_join(top_tb, by = ".master_row_id") %>%
    dplyr::mutate(
      Match_Confidence = dplyr::coalesce(.data$Match_Confidence, "Unmatched")
    )
}

#' Build New Data Cut Diagnostic Bundle
#'
#' Summarises schema coverage, dropped papers, grain conflicts, and QA flags for newly ingested data cuts.
#'
#' @param pipe_res Named list returned by `make_he_pipeline_results_ls()`.
#'
#' @return Named list of diagnostic tables for new data cuts.
#' @export
make_new_data_diagnostics_ls <- function(pipe_res) {
  mci <- pipe_res$stage4_ls$master_ci_tb
  list(
    scaled_ci_issues   = validate_scaled_ci_bounds(mci),
    cost_sign_issues   = validate_cost_direction_signs(mci),
    pipe_or_tie_rows   = validate_multi_arm_and_pipe_rows(mci),
    missingness_report = validate_missing_core_fields(mci),
    conversion_flags   = pipe_res$stage4_ls$conversion_audit_tb %>%
      dplyr::filter(!(.data$Audit_Status %in% c("OK", "Aligned_With_Official")) | is.na(.data$Audit_Status))
  )
}

#' Build Nominations Distribution Summary Table
#'
#' Summarises nominated intervention counts across target Prevention First categories.
#'
#' @param nom_tb Tibble of nominated intervention records.
#' @param target_pf_cats_chr Character vector of target Prevention First (PF) category labels.
#' @param expand_pf_tokens_1L_lgl Logical scalar; whether multi-valued PF category tokens should be split into individual rows.
#' @param exclude_med_neuro_1L_lgl Logical scalar; whether to exclude medical/neurological non-mental-health entries.
#'
#' @return Tibble of nomination counts and percentages by PF category.
#' @export
make_nominations_dist_tb <- function(nom_tb,
                                     target_pf_cats_chr = character(),
                                     expand_pf_tokens_1L_lgl = TRUE,
                                     exclude_med_neuro_1L_lgl = TRUE) {
  clean_field_chr <- function(df, candidates_chr) {
    col_1L <- get_first_col_chr(df, candidates_chr)
    if (is.na(col_1L)) return(rep(NA_character_, nrow(df)))
    val <- stringr::str_replace_all(as.character(df[[col_1L]]), "[\\r\\n\\t]+", " ") %>%
      stringr::str_squish()
    dplyr::if_else(
      is.na(val) | !nzchar(val) | stringr::str_to_upper(val) %in% c("NA", "NS", "NONE", "\u2014", "-"),
      NA_character_,
      val
    )
  }

  work_tb <- nom_tb %>%
    dplyr::mutate(
      .row_id           = dplyr::row_number(),
      PF_Category_Raw   = transform_to_split_pf_categories_chr(.data[["PF category"]]),
      PF_Category       = transform_to_clean_code_str(.data[["PF_Category_Raw"]], "Other"),
      Intervention_Type = transform_to_clean_code_str(.data[["SPT code"]], "General / Unspecified", domain_1L = "spt"),
      Disorder          = transform_to_clean_code_str(.data[["Disorder code"]], "Unspecified", domain_1L = "disorder"),
      Severity          = transform_to_clean_code_str(.data[["Severity code"]], "Unspecified", domain_1L = "severity"),
      Population        = transform_to_clean_code_str(.data[["Population age code"]], "Unspecified"),
      Population        = dplyr::if_else(
        stringr::str_to_lower(.data[["Population"]]) == "unspecified",
        "Unspecified",
        stringr::str_to_upper(.data[["Population"]])
      ),
      .nom_name         = clean_field_chr(., c("Intervention Name", "Intervention_Name", "Intervention"))
    )

  if (isTRUE(exclude_med_neuro_1L_lgl)) {
    med_neuro_lgl <- stringr::str_detect(
      stringr::str_to_lower(work_tb[["PF_Category"]]),
      "medication|pharmacotherap|neuromodulation"
    ) | stringr::str_to_upper(work_tb[["Intervention_Type"]]) %in% c("DBS", "TMS", "RTMS", "ECT", "TDCS")

    work_tb <- work_tb[!med_neuro_lgl, , drop = FALSE]
  }

  work_tb <- work_tb %>%
    dplyr::mutate(
      .nom_desc_full = sprintf("[Nominated] %s", dplyr::coalesce(.data[[".nom_name"]], "Nominated service/support"))
    )

  if (isTRUE(expand_pf_tokens_1L_lgl)) {
    work_tb <- work_tb %>%
      tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], target_pf_cats_chr = target_pf_cats_chr)
      ) %>%
      dplyr::distinct(.data[[".row_id"]], .data[["PF_Category"]], .keep_all = TRUE)
  } else {
    work_tb <- work_tb %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], target_pf_cats_chr = target_pf_cats_chr)
      )
  }

  grp_vars_chr <- c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")

  work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Nom_Total         = dplyr::n(),
      Nom_Interventions = make_summary_of_extra_col(.data[[".nom_desc_full"]], sep_1L = " || "),
      .groups           = "drop"
    )
}

#' Filter Non-Australian International Comparisons
#'
#' Extracts non-Australian study comparisons from a pooled evaluation dataset.
#'
#' @param data_tb Tibble of cost-effectiveness comparisons to summarise or prepare.
#'
#' @return Tibble containing international (non-Australian) comparisons.
#' @export
make_non_aus_intl_tb <- function(data_tb) {
  country_chr <- stringr::str_to_lower(stringr::str_trim(
    dplyr::coalesce(get_optional_vec(data_tb, c("Country", "Study_Country"), "character"), "")
  ))
  curr_chr <- stringr::str_to_upper(stringr::str_trim(
    dplyr::coalesce(get_optional_vec(data_tb, c("Source_Currency", "Currency"), "character"), "")
  ))

  # International = any study whose Country is present and not Australia
  # (fallback to Source_Currency != "AUD" only when Country is blank)
  is_intl_lgl <- dplyr::case_when(
    nzchar(country_chr) ~ !stringr::str_detect(country_chr, "\\baustralia\\b"),
    nzchar(curr_chr)    ~ curr_chr != "AUD",
    TRUE                ~ FALSE
  )

  res_txt_chr <- get_optional_vec(data_tb, c("Final_Result_Text", "Result_Text"), "character")
  if (is.null(res_txt_chr) || length(res_txt_chr) != nrow(data_tb)) {
    res_txt_chr <- rep("", nrow(data_tb))
  }
  sw_inc_c_dbl <- get_optional_vec(data_tb, "Incremental_Cost", "numeric")
  sw_inc_o_dbl <- get_optional_vec(data_tb, "Incremental_Outcome", "numeric")
  sw_raw_lgl   <- get_optional_vec(data_tb, c("SW_Quadrant", "SW_Quadrant_lgl"), "logical")
  sw_quad_lgl  <- get_sw_quadrant_lgl(
    text_chr     = res_txt_chr,
    inc_cost_dbl = sw_inc_c_dbl,
    inc_out_dbl  = sw_inc_o_dbl,
    sw_flag_lgl  = sw_raw_lgl
  )

  data_tb %>%
    dplyr::mutate(
      Is_International = is_intl_lgl,
      CE_Probability = dplyr::coalesce(
        get_optional_vec(., c("CE_Probability", "Prob_CE", "Probability_CE", "CE_Prob"), "numeric"),
        NA_real_
      ),
      Converted_AUD_Threshold = dplyr::coalesce(
        get_optional_vec(., c("Converted_AUD_Threshold", "Threshold_AUD", "CE_Threshold_AUD"), "numeric"),
        NA_real_
      ),
      SW_Quadrant = sw_quad_lgl,
      Cost_P_Value = dplyr::coalesce(
        get_optional_vec(., c("Cost_P_Value", "Cost_p_val", "Cost_P"), "numeric"),
        NA_real_
      ),
      Outcome_P_Value = dplyr::coalesce(
        get_optional_vec(., c("Outcome_P_Value", "Outcome_p_val", "Outcome_P"), "numeric"),
        NA_real_
      )
    )
}

#' Make Tab 5A Overlapping Metrics Review table (INMB/CBA rows dropped where ICER exists)
#' @param base_tb Reviewer base tibble.
#' @param prio_subset_lbl_1L_chr Optional display header for priority-perspective subset column.
#' @return Audit tibble of overlapping metric rows.
#' @export
make_overlap_review_tb <- function(base_tb, prio_subset_lbl_1L_chr = NULL) {
  grp_tb <- base_tb |>
    dplyr::mutate(
      .grp_key = paste(
        .data[["Study_ID"]],
        tolower(stringr::str_squish(.data[["Intervention"]])),
        tolower(stringr::str_squish(.data[["Comparator"]])),
        transform_horizon_safe_chr(.data[["Time_Horizon"]]),
        tolower(stringr::str_squish(.data[["Perspective"]])),
        sep = "||"
      )
    )

  kept_lookup <- grp_tb |>
    dplyr::filter(.data[["In_Priority_Set_lgl"]]) |>
    dplyr::group_by(.data[[".grp_key"]]) |>
    dplyr::summarise(
      Kept_Metric = paste(
        utils::head(unique(paste0(.data[["Outcome_Metric"]], ": ", .data[["Extracted_Result"]], " [", .data[["Reviewer_Verdict"]], "]")), 2L),
        collapse = " | "
      ),
      .groups = "drop"
    )

  drop_tb <- grp_tb |>
    dplyr::filter(!.data[["Is_Excluded_Interv_lgl"]], !.data[["In_Priority_Set_lgl"]]) |>
    dplyr::left_join(kept_lookup, by = ".grp_key") |>
    dplyr::arrange(.data[["Author_Year"]], .data[["Sheet_Row"]])

  out_tb <- dplyr::transmute(
    drop_tb,
    `Author / Year`                            = .data[["Author_Year"]],
    `Study ID`                                 = .data[["Study_ID"]],
    `Comparison (Intervention vs. Comparator)` = .data[["Comparison"]],
    `Perspective`                              = .data[["Perspective"]],
    `Time Horizon`                             = .data[["Time_Horizon"]],
    `Dropped Metric`                           = .data[["Outcome_Metric"]],
    `Dropped Result`                           = .data[["Extracted_Result"]],
    `Dropped Verdict`                          = .data[["Reviewer_Verdict"]],
    `Kept Primary Metric in Same Cell`         = dplyr::coalesce(.data[["Kept_Metric"]], "—"),
    `Sheet Row`                                = .data[["Sheet_Row"]]
  )
  add_optional_prio_col_tb(out_tb, drop_tb, prio_subset_lbl_1L_chr)
}

#' Audit qa_overrides_37_tb against visual_compare_tb for silent misses (Report 1)
#'
#' @param overrides_tb ingested_ls$qa_overrides_37_tb.
#' @param vc_tb aus_def$pipe_ls$visual_compare_tb.
#' @return Tibble indicating matched row counts for every override entry.
#' @export
make_override_audit_tb <- function(overrides_tb, vc_tb) {
  norm_chr <- function(x) tolower(trimws(dplyr::coalesce(as.character(x), "")))
  n_match <- vapply(seq_len(nrow(overrides_tb)), function(i) {
    ov <- overrides_tb[i, , drop = FALSE]
    hit <- norm_chr(vc_tb$Paper_id) == norm_chr(ov$Paper_id)
    for (col in c("Perspective", "Time_Horizon", "Outcome_Measure")) {
      val <- norm_chr(ov[[col]])
      if (nzchar(val) && col %in% names(vc_tb)) {
        hit <- hit & (norm_chr(vc_tb[[col]]) == val)
      }
    }
    int_ov <- trimws(dplyr::coalesce(as.character(ov$Final_Intervention), ""))
    if (nzchar(int_ov) && "Final_Intervention" %in% names(vc_tb)) {
      is_contains <- startsWith(int_ov, "contains:")
      pat <- if (is_contains) sub("^contains:", "", int_ov) else int_ov
      hit <- hit & grepl(pat, dplyr::coalesce(vc_tb$Final_Intervention, ""),
                         ignore.case = is_contains, fixed = !is_contains)
    }
    sum(hit, na.rm = TRUE)
  }, integer(1))

  overrides_tb |>
    dplyr::mutate(
      Matched_VC_Rows = n_match,
      Audit_Status    = dplyr::if_else(.data$Matched_VC_Rows == 0L, "SILENT_MISS", "Matched")
    ) |>
    dplyr::arrange(.data$Audit_Status, .data$Paper_id)
}


#' Compute Paper-Level PPP and CPI Conversion Factors
#'
#' Calculates source-to-target general and health conversion factors for each study based on country, currency, and price year.
#'
#' @param study_meta_tb Tibble of resolved study-level currency and price-year metadata built by `make_study_meta_tb()`.
#' @param macro_index_tb Tibble of country-year price indices and PPP conversion factors built by `make_macro_index_tb()`.
#' @param target_country_chr Scalar character name or ISO3 code of the target country (default `"Australia"`).
#' @param target_currency_chr Scalar three-letter ISO currency code for harmonised outputs (default `"AUD"`).
#' @param target_price_year_int Integer scalar target price year for inflation and PPP harmonisation (default `2024L`).
#' @param ccemg_order_chr Scalar character string specifying CCEMG conversion order (`"inflate_then_ppp"` or `"ppp_then_inflate"`).
#' @param missing_recent_index_chr Scalar character policy for handling missing recent price indices (`"extrapolate_cagr"`, `"clamp_latest"`, or `"na"`).
#' @param max_extrap_years_int Integer scalar maximum number of years permitted when extrapolating missing recent price indices.
#'
#' @return Tibble of paper-level conversion factors, index tracks, and diagnostic notes.
#' @export
make_paper_conversion_tb <- function(
    study_meta_tb,
    macro_index_tb,
    target_country_chr = "Australia",
    target_currency_chr = "AUD",
    target_price_year_int = 2024L,
    ccemg_order_chr = c("inflate_then_ppp", "ppp_then_inflate"),
    missing_recent_index_chr = c("extrapolate_cagr", "clamp_latest", "na"),
    max_extrap_years_int = 3L
) {
  ccemg_order_chr          <- match.arg(ccemg_order_chr)
  missing_recent_index_chr <- match.arg(missing_recent_index_chr)
  yr1                      <- as.integer(target_price_year_int)

  norm_key <- function(x) {
    stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), "")))
  }

  std_country <- function(x) {
    cc_tb <- get_canonical_country_curr_tb()
    xl <- norm_key(x)
    dplyr::coalesce(cc_tb$Country_Canonical[match(xl, cc_tb$Alias_Key)], xl)
  }

  idx_tb <- macro_index_tb %>%
    dplyr::mutate(
      .ctry_key           = std_country(.data$Country),
      .curr_key           = stringr::str_to_upper(stringr::str_squish(as.character(.data$Currency_Code))),
      Year                = suppressWarnings(as.integer(.data$Year)),
      Health_Price_Index  = suppressWarnings(as.numeric(.data$Health_Price_Index)),
      General_Price_Index = suppressWarnings(as.numeric(.data$General_Price_Index)),
      Health_PPP          = suppressWarnings(as.numeric(.data$Health_PPP)),
      General_PPP         = suppressWarnings(as.numeric(.data$General_PPP))
    )

  tgt_key  <- std_country(target_country_chr)
  tgt_ctry <- idx_tb %>% dplyr::filter(.data$.ctry_key == tgt_key)
  if (nrow(tgt_ctry) == 0L) {
    stop(sprintf("Target country '%s' not found in macro_index_tb.", target_country_chr))
  }

  # Pull a country's full time series (matches Country first, else unique non-EUR currency)
  get_ctry_series <- function(ctry_key, curr_key) {
    sub <- idx_tb[idx_tb$.ctry_key == ctry_key, , drop = FALSE]
    if (nrow(sub) >= 1L) return(sub)
    if (nzchar(curr_key) && curr_key != "EUR") {
      sub2 <- idx_tb[idx_tb$.curr_key == curr_key, , drop = FALSE]
      if (dplyr::n_distinct(sub2$.ctry_key) == 1L) return(sub2)
    }
    idx_tb[0L, , drop = FALSE]
  }

  # Resolve a single year from ONE series column, with optional recent-year lag handling
  resolve_year_val <- function(ctry_df, col_nm, yr_int, allow_cagr_lgl = TRUE) {
    if (nrow(ctry_df) == 0L || is.na(yr_int) || !(col_nm %in% names(ctry_df))) {
      return(list(val = NA_real_, status = "Missing"))
    }
    valid <- ctry_df[!is.na(ctry_df[[col_nm]]) & ctry_df[[col_nm]] > 0, c("Year", col_nm), drop = FALSE]
    if (nrow(valid) == 0L) return(list(val = NA_real_, status = "Missing"))
    valid <- valid[order(valid$Year), , drop = FALSE]

    exact <- valid[valid$Year == yr_int, , drop = FALSE]
    if (nrow(exact) >= 1L) {
      return(list(val = exact[[col_nm]][1L], status = "Observed"))
    }

    # Publication-lag handling only for years strictly AFTER the latest observed year
    y_max <- max(valid$Year)
    gap   <- yr_int - y_max
    if (gap <= 0L || gap > max_extrap_years_int || missing_recent_index_chr == "na") {
      return(list(val = NA_real_, status = "Missing"))
    }

    v_max <- valid[[col_nm]][valid$Year == y_max][1L]
    if (missing_recent_index_chr == "clamp_latest" || !isTRUE(allow_cagr_lgl) || nrow(valid) < 2L) {
      return(list(val = v_max, status = sprintf("Clamped_%dyr_From_%d", gap, y_max)))
    }

    # Trailing 2-year (or 1-year) CAGR, bounded safely to [-2%, +12%] per year
    anchor_cands <- valid$Year[valid$Year <= (y_max - 1L) & valid$Year >= (y_max - 2L)]
    y_prev       <- if (length(anchor_cands) > 0L) min(anchor_cands) else max(valid$Year[valid$Year < y_max])
    v_prev       <- valid[[col_nm]][valid$Year == y_prev][1L]
    cagr         <- (v_max / v_prev)^(1 / (y_max - y_prev)) - 1
    cagr_capped  <- min(max(cagr, -0.02), 0.12)

    list(
      val    = v_max * (1 + cagr_capped)^gap,
      status = sprintf("Projected_%dyr_CAGR_From_%d", gap, y_max)
    )
  }

  # Same-series price ratio (t0 -> t1): both endpoints MUST come from the same index column
  resolve_pi_ratio <- function(ctry_df, yr_from, yr_to, track_prefix) {
    if (is.na(yr_from) || is.na(yr_to)) return(list(ratio = NA_real_, fb = NA, status = "Missing"))
    if (yr_from == yr_to) return(list(ratio = 1, fb = FALSE, status = "Same_Year"))

    pi_cols <- if (track_prefix == "Health") c("Health_Price_Index", "General_Price_Index") else "General_Price_Index"
    for (col_nm in pi_cols) {
      v_from <- resolve_year_val(ctry_df, col_nm, yr_from, allow_cagr_lgl = TRUE)
      v_to   <- resolve_year_val(ctry_df, col_nm, yr_to,   allow_cagr_lgl = TRUE)
      if (!is.na(v_from$val) && !is.na(v_to$val)) {
        st <- if (v_from$status == "Observed" && v_to$status == "Observed") {
          "Observed"
        } else {
          paste(unique(setdiff(c(v_from$status, v_to$status), "Observed")), collapse = "; ")
        }
        return(list(
          ratio  = v_to$val / v_from$val, # > 1 inflates older years; < 1 deflates 2025/2026 to 2024
          fb     = (track_prefix == "Health" && col_nm == "General_Price_Index"),
          status = st
        ))
      }
    }
    list(ratio = NA_real_, fb = NA, status = "Missing")
  }

  # Same-series PPP ratio at year yr_ppp: both source and target MUST come from the same PPP column
  resolve_ppp_ratio <- function(src_df, tgt_df, yr_ppp, same_curr_lgl, track_prefix) {
    if (isTRUE(same_curr_lgl)) return(list(ratio = 1, fb = FALSE, status = "Same_Currency"))
    ppp_cols <- if (track_prefix == "Health") c("Health_PPP", "General_PPP") else "General_PPP"
    for (col_nm in ppp_cols) {
      s_p <- resolve_year_val(src_df, col_nm, yr_ppp, allow_cagr_lgl = FALSE) # never CAGR-extrapolate PPPs; clamp only
      t_p <- resolve_year_val(tgt_df, col_nm, yr_ppp, allow_cagr_lgl = FALSE)
      if (!is.na(s_p$val) && !is.na(t_p$val)) {
        st <- if (s_p$status == "Observed" && t_p$status == "Observed") {
          "Observed"
        } else {
          paste(unique(setdiff(c(s_p$status, t_p$status), "Observed")), collapse = "; ")
        }
        return(list(
          ratio  = t_p$val / s_p$val,
          fb     = (track_prefix == "Health" && col_nm == "General_PPP"),
          status = st
        ))
      }
    }
    list(ratio = NA_real_, fb = NA, status = "Missing")
  }

  compute_track_ls <- function(src_df, tgt_df, yr0, yr1, same_curr_lgl, track_prefix) {
    # Order 1 (CCEMG preferred): Inflate/Deflate in source country (yr0 -> yr1), then PPP at yr1 (2024)
    pi1  <- resolve_pi_ratio(src_df, yr0, yr1, track_prefix)
    ppp1 <- resolve_ppp_ratio(src_df, tgt_df, yr1, same_curr_lgl, track_prefix)
    can1 <- !is.na(pi1$ratio) && !is.na(ppp1$ratio)

    # Order 2 fallback: PPP at yr0, then Inflate/Deflate in target country (yr0 -> yr1)
    ppp2 <- resolve_ppp_ratio(src_df, tgt_df, yr0, same_curr_lgl, track_prefix)
    pi2  <- resolve_pi_ratio(tgt_df, yr0, yr1, track_prefix)
    can2 <- !is.na(pi2$ratio) && !is.na(ppp2$ratio)

    use1 <- (ccemg_order_chr == "inflate_then_ppp" && can1) ||
      (ccemg_order_chr == "ppp_then_inflate" && !can2 && can1)

    if (use1) {
      st_parts <- unique(setdiff(c(pi1$status, ppp1$status), c("Observed", "Same_Year", "Same_Currency")))
      return(list(
        cpi      = pi1$ratio,
        ppp      = ppp1$ratio,
        comb     = pi1$ratio * ppp1$ratio,
        method   = "inflate_then_ppp",
        fallback = isTRUE(pi1$fb) || isTRUE(ppp1$fb),
        status   = if (length(st_parts) == 0L) "Observed" else paste(st_parts, collapse = "; ")
      ))
    }
    if (can2) {
      st_parts <- unique(setdiff(c(pi2$status, ppp2$status), c("Observed", "Same_Year", "Same_Currency")))
      return(list(
        cpi      = pi2$ratio,
        ppp      = ppp2$ratio,
        comb     = pi2$ratio * ppp2$ratio,
        method   = "ppp_then_inflate",
        fallback = isTRUE(pi2$fb) || isTRUE(ppp2$fb),
        status   = if (length(st_parts) == 0L) "Observed" else paste(st_parts, collapse = "; ")
      ))
    }
    list(cpi = NA_real_, ppp = NA_real_, comb = NA_real_, method = NA_character_, fallback = NA, status = "Missing")
  }
  meta_tb <- study_meta_tb %>%
    dplyr::mutate(
      Paper_id          = as.character(.data$Paper_id),
      Country           = if ("Country" %in% names(study_meta_tb)) as.character(.data$Country) else NA_character_,
      Source_Currency   = if ("Source_Currency" %in% names(study_meta_tb)) stringr::str_to_upper(as.character(.data$Source_Currency)) else NA_character_,
      Source_Price_Year = suppressWarnings(as.integer(.data$Source_Price_Year))
    ) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)

  rows_ls <- lapply(seq_len(nrow(meta_tb)), function(i) {
    pid      <- meta_tb$Paper_id[i]
    ctry_raw <- meta_tb$Country[i]
    ctry_key <- std_country(ctry_raw)
    curr_key <- dplyr::coalesce(meta_tb$Source_Currency[i], "")
    yr0      <- meta_tb$Source_Price_Year[i]

    src_df <- get_ctry_series(ctry_key, curr_key)
    resolved_curr <- dplyr::coalesce(
      if (nzchar(curr_key)) curr_key else NA_character_,
      if (nrow(src_df) > 0L) stats::na.omit(src_df$.curr_key)[1L] else NA_character_
    )
    same_curr <- !is.na(resolved_curr) && resolved_curr == stringr::str_to_upper(target_currency_chr)

    hc_ls  <- compute_track_ls(src_df, tgt_ctry, yr0, yr1, same_curr, "Health")
    gen_ls <- compute_track_ls(src_df, tgt_ctry, yr0, yr1, same_curr, "General")

    adj_dir <- dplyr::case_when(
      is.na(yr0) ~ NA_character_,
      yr0 < yr1  ~ "Inflate",
      yr0 > yr1  ~ "Deflate",
      TRUE       ~ "Same_Year"
    )

    tibble::tibble(
      Paper_id                  = pid,
      Country                   = ctry_raw,
      Source_Currency           = resolved_curr,
      Source_Price_Year         = yr0,
      Target_Currency           = target_currency_chr,
      Target_Price_Year         = yr1,
      Adjustment_Direction      = adj_dir,
      Health_CPI_Factor         = round(hc_ls$cpi, 5L),
      Health_PPP_Factor         = round(hc_ls$ppp, 5L),
      Health_Combined_Factor    = round(hc_ls$comb, 5L),
      Health_Index_Fallback_Lgl = hc_ls$fallback,
      Health_Index_Status       = hc_ls$status,
      General_CPI_Factor        = round(gen_ls$cpi, 5L),
      General_PPP_Factor        = round(gen_ls$ppp, 5L),
      General_Combined_Factor   = round(gen_ls$comb, 5L),
      General_Index_Status      = gen_ls$status,
      CCEMG_Method              = dplyr::coalesce(hc_ls$method, gen_ls$method)
    )
  })

  dplyr::bind_rows(rows_ls)
}

#' Build Deduplicated Paper-Level Metadata Table
#'
#' Consolidates study-level bibliographic, design, country, and quality fields keyed by `Paper_id`.
#'
#' @param extended_tb Tibble representing the raw or validated Extended extraction sheet.
#' @param summary_tb Tibble representing the Summary extraction sheet or a cohort summary table.
#'
#' @return Tibble with one metadata row per `Paper_id`.
#' @export
make_paper_metadata_tb <- function(
    extended_tb,
    summary_tb
) {
  extended_tb %>%
    dplyr::transmute(
      Paper_id = paper_id,
      Author_Year,
      Country,
      Population_Extract = `Population extract`,
      Diagnosis,
      Setting_Category,
      Study_Design = `Study design (Cleaned)`,
      Intervention_Category_Raw = Intervention_Category
    ) %>%
    dplyr::mutate(
      .cat_ls = purrr::map(
        Intervention_Category_Raw,
        get_intervention_category_components
      ),
      Intervention_Category    = purrr::map_chr(.cat_ls, "Intervention_Category"),
      Intervention_Subcategory = purrr::map_chr(.cat_ls, "Intervention_Subcategory")
    ) %>%
    dplyr::select(-.cat_ls) %>%
    dplyr::left_join(
      summary_tb %>%
        dplyr::group_by(Paper_id) %>%
        dplyr::summarise(
          Quality = dplyr::first(stats::na.omit(Quality)),
          .groups = "drop"
        ),
      by = "Paper_id"
    )
}

#' Return canonical Planning Framework parent-chapter mapping table
make_pf_parent_map_tb <- function() {
  s1_1L <- "Planning Framework Stream 1: Primary and Specialised Clinical Ambulatory Mental Health Care Services"
  s2_1L <- "Planning Framework Stream 2: Specialised Mental Health Community Support Services"
  s3_1L <- "Planning Framework Stream 3: Specialised Bed-Based Mental Health Care Services"
  s5_1L <- "Planning Framework Stream 5: Mental Health Promotion"

  pf_cat_chr <- c(
    # Stream 1 (8)
    "Acute Care Teams",
    "Care Coordination and Liaison Services",
    "Clinical Community Treatment Teams",
    "Consultation Liaison",
    "Day Programs",
    "Other Structured / Lifestyle Interventions",
    "Primary Care",
    "Screen & Guide",
    "Structured Psychological Therapies (SPT)",
    # Stream 2 (4)
    "Family and Carer Support",
    "Peer Work",
    "Sub-Acute Services (Residential)",
    "Support and Rehabilitation Services",
    "Other",
    # Stream 3 (5)
    "Acute Inpatient Services (Hospital)", # Parent_Order corrected from 2 -> 3
    "Non-Acute Extended Treatment and Rehabilitation Services",
    "Non-extended acute treatment services (nursing home)",
    "Sub-Acute Services (Hospital)",
    "Sub-Acute Services (Step Up / Step Down)",
    # Stream 5 (2)
    "Mass Promotion of Help-Seeking Attitudes and Behaviours",
    "Structured psychoeducation for help-seeking",
    # # Other (2)
    # "Other",
    # "Screen & Guide",
    # Out of scope (2 spelling variants across CE and nominations sheets)
    "Medications and procedures (out of scope)",
    "Medications and Procedures (not in scope)"
  )

  tibble::tibble(
    PF_Category = pf_cat_chr,
    PF_Category_Key = stringr::str_to_lower(stringr::str_squish(pf_cat_chr)),
    PF_Parent_Category = c(
      rep(s1_1L, 10L),
      rep(s2_1L, 4L),
      rep(s3_1L, 5L),
      rep(s5_1L, 2L),
      # rep("OTHER", 2L),
      rep("OUT OF SCOPE", 2L)
    ),
    Parent_Order = c(
      rep(1L, 10L),
      rep(2L, 4L),
      rep(3L, 5L),
      rep(4L, 2L),
      # rep(5L, 2L),
      rep(NA_integer_, 2L)
    ),
    Include_In_Menu = c(rep(TRUE, 21L), FALSE, FALSE)
  )
}

#' Make deduplicated parent-chapter CE comparison counts
#'
#' Counts distinct HQ CE comparisons and papers per `PF_Parent_Category` so
#' comparisons mapped to multiple sibling sub-categories within the same parent
#' stream are not double-counted in chapter summaries.
#'
#' @param source_hq_tb Pooled high-quality coded tibble (pre-menu aggregation).
#' @param pf_col_1L_chr Fallback column holding `PF_Category` tokens when
#'   `PF_Category` is absent or all `NA` in `source_hq_tb`.
#' @param parent_map_tb Parent-chapter mapping tibble from `make_pf_parent_map_tb()`.
#' @param drop_excluded_1L_lgl Logical; drop excluded (`Include_In_Menu == FALSE`) rows.
#' @return Tibble with one row per `PF_Parent_Category` and unique comparison/paper counts.
#' @export
make_parent_chapter_summary_tb <- function(
    source_hq_tb,
    pf_col_1L_chr        = "Class_PF_Category",
    parent_map_tb        = make_pf_parent_map_tb(),
    drop_excluded_1L_lgl = TRUE
) {
  empty_tb <- tibble::tibble(
    PF_Parent_Category   = character(0L),
    Aus_Unique_Comp_N    = integer(0L),
    Aus_Unique_Papers_N  = integer(0L),
    Intl_Unique_Comp_N   = integer(0L),
    Intl_Unique_Papers_N = integer(0L)
  )
  if (is.null(source_hq_tb) || !is.data.frame(source_hq_tb) || nrow(source_hq_tb) == 0L) {
    return(empty_tb)
  }

  work_tb <- dplyr::mutate(source_hq_tb, .ce_row_id = dplyr::row_number())
  has_harm_pf_lgl <- "PF_Category" %in% names(work_tb) && !all(is.na(work_tb[["PF_Category"]]))
  if (!has_harm_pf_lgl) {
    if (!is.null(pf_col_1L_chr) && nzchar(pf_col_1L_chr) && pf_col_1L_chr %in% names(work_tb)) {
      work_tb[["PF_Category"]] <- as.character(work_tb[[pf_col_1L_chr]])
    } else {
      stop("Could not locate a `PF_Category` column in `source_hq_tb`.", call. = FALSE)
    }
  }

  exp_tb <- if (exists("transform_to_expand_pf_tokens", mode = "function")) {
    transform_to_expand_pf_tokens(work_tb)
  } else {
    work_tb
  }

  # Base-R fallback split if any pipe-delimited tokens remain
  pf_chr <- dplyr::coalesce(as.character(exp_tb[["PF_Category"]]), "Other")
  if (any(grepl("\\|", pf_chr))) {
    toks_ls <- lapply(strsplit(pf_chr, "\\s*\\|\\s*"), function(v_chr) {
      v_chr <- stringr::str_squish(v_chr)
      v_chr <- v_chr[nzchar(v_chr)]
      if (length(v_chr) == 0L) "Other" else unique(v_chr)
    })
    exp_tb <- exp_tb[rep(seq_len(nrow(exp_tb)), lengths(toks_ls)), , drop = FALSE]
    exp_tb[["PF_Category"]] <- unlist(toks_ls, use.names = FALSE)
  }

  exp_tb <- exp_tb %>%
    add_pf_parent_hierarchy_tb(
      parent_map_tb        = parent_map_tb,
      drop_excluded_1L_lgl = drop_excluded_1L_lgl
    ) %>%
    dplyr::distinct(.data[[".ce_row_id"]], .data[["PF_Parent_Category"]], .keep_all = TRUE)

  if (nrow(exp_tb) == 0L) return(empty_tb)

  exp_tb %>%
    dplyr::mutate(
      .is_aus  = dplyr::coalesce(as.character(.data[["Cohort"]]), "") == "Australia",
      .is_intl = dplyr::coalesce(as.character(.data[["Cohort"]]), "") == "International"
    ) %>%
    dplyr::group_by(.data[["PF_Parent_Category"]]) %>%
    dplyr::summarise(
      Aus_Unique_Comp_N    = as.integer(dplyr::n_distinct(dplyr::if_else(.data[[".is_aus"]],  .data[[".ce_row_id"]], NA_integer_), na.rm = TRUE)),
      Aus_Unique_Papers_N  = as.integer(dplyr::n_distinct(dplyr::if_else(.data[[".is_aus"]],  as.character(.data[["Paper_id"]]), NA_character_), na.rm = TRUE)),
      Intl_Unique_Comp_N   = as.integer(dplyr::n_distinct(dplyr::if_else(.data[[".is_intl"]], .data[[".ce_row_id"]], NA_integer_), na.rm = TRUE)),
      Intl_Unique_Papers_N = as.integer(dplyr::n_distinct(dplyr::if_else(.data[[".is_intl"]], as.character(.data[["Paper_id"]]), NA_character_), na.rm = TRUE)),
      .groups              = "drop"
    )
}

#' Build Prevention First Summary Table at Specified Grouping Level
#'
#' Aggregates paper and comparison counts and cost-effectiveness breakdowns across `grp_cols_chr`.
#'
#' @param data_tb Tibble of cost-effectiveness comparisons to summarise or prepare.
#' @param grp_cols_chr Character vector of grouping column names for stratified summaries.
#'
#' @return Tibble summarising counts and percentages for the requested grouping level.
#' @export
make_pf_summary_level_tb <- function(data_tb, grp_cols_chr) {
  stopifnot(is.data.frame(data_tb), length(grp_cols_chr) >= 1L)

  work_tb <- data_tb %>%
    dplyr::mutate(
      .pf_cat = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_PF_Category", "character")), ""),
        "Unspecified"
      ),
      .sub_cat = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_SPT_Code", "character")), ""),
        "None / NA"
      ),
      .intervention = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Intervention_Rich", "character")), ""),
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_Intervention_Desc", "character")), ""),
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Final_Intervention", "character")), ""),
        "Unspecified"
      ),
      .ce_class = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "CE_Classification", "character")), ""),
        "Uncertain"
      ),
      .cost_lo = get_vec_typed(., "Cost_CI_Lower", "numeric"),
      .cost_hi = get_vec_typed(., "Cost_CI_Upper", "numeric"),
      .out_lo  = get_vec_typed(., "Outcome_CI_Lower", "numeric"),
      .out_hi  = get_vec_typed(., "Outcome_CI_Upper", "numeric"),

      # Significant cost changes only when CI bounds lie strictly on one side of 0
      .cost_saving_lgl = !is.na(.data$.cost_lo) & !is.na(.data$.cost_hi) &
        (.data$.cost_lo < 0) & (.data$.cost_hi < 0),
      .cost_inc_lgl = !is.na(.data$.cost_lo) & !is.na(.data$.cost_hi) &
        (.data$.cost_lo > 0) & (.data$.cost_hi > 0),
      .cost_unc_lgl = !.data$.cost_saving_lgl & !.data$.cost_inc_lgl,

      # Significant outcome changes only when CI bounds lie strictly on one side of 0
      .out_pos_lgl = !is.na(.data$.out_lo) & !is.na(.data$.out_hi) &
        (.data$.out_lo > 0) & (.data$.out_hi > 0),
      .out_neg_lgl = !is.na(.data$.out_lo) & !is.na(.data$.out_hi) &
        (.data$.out_lo < 0) & (.data$.out_hi < 0),
      .out_unc_lgl = !.data$.out_pos_lgl & !.data$.out_neg_lgl,

      # Cost-effectiveness counts
      .ce_unc_lgl = stringr::str_detect(.data$.ce_class, stringr::regex("uncertain", ignore_case = TRUE)),
      .ce_yes_lgl = !.data$.ce_unc_lgl &
        (stringr::str_detect(.data$.ce_class, "^CE(\\s|$|\\()") | (.data$.ce_class == "Marginally CE")),
      .ce_no_lgl  = !.data$.ce_unc_lgl & !.data$.ce_yes_lgl &
        stringr::str_detect(.data$.ce_class, "^Not CE")
    )

  col_map_chr <- c(
    PF_Category  = ".pf_cat",
    Sub_Category = ".sub_cat",
    Intervention = ".intervention"
  )
  grp_internal_chr <- unname(col_map_chr[grp_cols_chr])
  if (any(is.na(grp_internal_chr))) {
    stop("Unsupported group column(s): ", paste(grp_cols_chr[is.na(grp_internal_chr)], collapse = ", "), call. = FALSE)
  }

  out_tb <- work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_internal_chr))) %>%
    dplyr::summarise(
      Comparisons              = dplyr::n(),
      Papers            = dplyr::n_distinct(stats::na.omit(get_vec_typed(dplyr::pick(dplyr::everything()), "Paper_id", "character"))),
      `Cost saving`       = sum(.data$.cost_saving_lgl, na.rm = TRUE),
      `Cost increasing`   = sum(.data$.cost_inc_lgl, na.rm = TRUE),
      `Uncertain cost impacts`   = sum(.data$.cost_unc_lgl, na.rm = TRUE),
      `Positive outcomes`  = sum(.data$.out_pos_lgl, na.rm = TRUE),
      `Negating outcomes`  = sum(.data$.out_neg_lgl, na.rm = TRUE),
      `Uncertain outcomes` = sum(.data$.out_unc_lgl, na.rm = TRUE),
      `Cost-effective`                = sum(.data$.ce_yes_lgl, na.rm = TRUE),
      `Not cost-effective`            = sum(.data$.ce_no_lgl, na.rm = TRUE),
      `Uncertain cost-effectiveness`      = sum(.data$.ce_unc_lgl, na.rm = TRUE),
      .groups             = "drop"
    )

  for (i in seq_along(grp_cols_chr)) {
    names(out_tb)[names(out_tb) == grp_internal_chr[i]] <- grp_cols_chr[i]
  }

  out_tb %>%
    dplyr::arrange(dplyr::desc(.data$Papers), dplyr::across(dplyr::all_of(grp_cols_chr)))
}

#' Make quick-filter pill bar targeting any column by header name
#' @param table_id_1L_chr `elementId` of the target `DT::datatable()`.
#' @param col_name_1L_chr Exact header name of the column to filter.
#' @param pills_ls List of pill definitions, each with `label`, `pattern`, and optional `regex` (`TRUE`/`FALSE`).
#'   When `regex` is omitted, patterns starting with `^` or containing `|` are treated as regex; all others as literal text.
#' @param bar_label_1L_chr Short label displayed left of the buttons.
#' @param df_opt Optional tibble/data frame used to compute pill hit counts when supplied.
#' @param show_all_pill_1L_lgl Logical; prepend an `"All"` reset pill.
#' @return `htmltools::tags$div` quick-filter bar.
#' @export
make_pill_filter_bar_html <- function(table_id_1L_chr,
                                      col_name_1L_chr,
                                      pills_ls,
                                      bar_label_1L_chr     = "Quick filter:",
                                      df_opt               = NULL,
                                      show_all_pill_1L_lgl = TRUE) {
  col_vals <- if (!is.null(df_opt) && is.data.frame(df_opt) && col_name_1L_chr %in% names(df_opt)) {
    dplyr::coalesce(as.character(df_opt[[col_name_1L_chr]]), "")
  } else {
    NULL
  }

  make_btn <- function(lbl, pat, is_rgx, active_lgl, cnt_opt = NULL) {
    oc <- sprintf(
      "window.valApplyPillFilter(this, %s, %s, %s, %s)",
      as.character(jsonlite::toJSON(table_id_1L_chr, auto_unbox = TRUE)),
      as.character(jsonlite::toJSON(col_name_1L_chr, auto_unbox = TRUE)),
      as.character(jsonlite::toJSON(pat,             auto_unbox = TRUE)),
      if (isTRUE(is_rgx)) "true" else "false"
    )
    htmltools::tags[["button"]](
      type    = "button",
      class   = if (isTRUE(active_lgl)) "vr-pill active" else "vr-pill",
      onclick = oc,
      lbl,
      if (!is.null(cnt_opt)) htmltools::tags[["span"]](class = "vr-pill-count", as.character(cnt_opt)) else NULL
    )
  }

  btns <- list()
  if (isTRUE(show_all_pill_1L_lgl)) {
    btns[[1L]] <- make_btn("All", "", FALSE, TRUE, if (!is.null(col_vals)) length(col_vals) else NULL)
  }

  for (p in pills_ls) {
    pat <- as.character(p[["pattern"]])
    is_rgx <- if (!is.null(p[["regex"]])) {
      isTRUE(p[["regex"]])
    } else {
      grepl("^\\^|\\|", pat)
    }
    cnt_v <- if (!is.null(col_vals)) {
      if (isTRUE(is_rgx)) {
        as.integer(sum(grepl(pat, col_vals)))
      } else {
        as.integer(sum(grepl(pat, col_vals, fixed = TRUE)))
      }
    } else {
      NULL
    }
    btns[[length(btns) + 1L]] <- make_btn(as.character(p[["label"]]), pat, is_rgx, FALSE, cnt_v)
  }

  htmltools::tags[["div"]](
    class = "vr-filter-bar",
    htmltools::tags[["span"]](class = "vr-filter-label", bar_label_1L_chr),
    btns
  )
}

#' Make a plain-English reviewer orientation callout card for HTML report tabs
#' @description Builds an `htmltools` callout box for the top of each validation
#'   report tab stating what is shown, how it was generated, and what reviewers
#'   should check.
#' @param what_1L_chr Length-1 character summary of what the tab displays.
#' @param how_1L_chr Length-1 character plain-English summary of how it was built.
#' @param action_1L_chr Length-1 character guidance on what reviewers need to do.
#' @param title_1L_chr Length-1 character heading (default `"Quick Guide for Reviewers"`).
#' @param accent_hex_1L_chr Length-1 character hex colour for left border accent.
#' @return An `htmltools` tag object ready for inclusion in Rmd chunks or `tagList()`.
#' @export
make_plain_english_tab_guide_html <- function(
    what_1L_chr,
    how_1L_chr,
    action_1L_chr,
    title_1L_chr      = "Quick Guide for Reviewers",
    accent_hex_1L_chr = "#1b6ca8"
) {
  htmltools::tags[["div"]](
    style = paste0(
      "background:#f7f9fc;border-left:4px solid ", accent_hex_1L_chr,
      ";border-radius:4px;padding:12px 16px;margin:8px 0 16px 0;font-size:0.95em;line-height:1.5;"
    ),
    htmltools::tags[["div"]](
      style = "font-weight:700;color:#1f2d3d;margin-bottom:6px;",
      title_1L_chr
    ),
    htmltools::tags[["ul"]](
      style = "margin:0;padding-left:18px;",
      htmltools::tags[["li"]](htmltools::tags[["strong"]]("What this shows: "), what_1L_chr),
      htmltools::tags[["li"]](htmltools::tags[["strong"]]("How it was generated: "), how_1L_chr),
      htmltools::tags[["li"]](htmltools::tags[["strong"]]("What to check: "), action_1L_chr)
    )
  )
}

#' Build Report 3 Policy Sensitivity Envelope from cached cohorts
#'
#' Keeps Neuromodulation IN scope by default and Prevention excluded per study protocol.
#' Uses update_to_filter_intl() directly for International presets and separates
#' SW-quadrant WTA rows ("per QALY/DALY lost", e.g., Paper 491) from NE-quadrant WTP sweeps.
#'
#' @param aus_def_ls Cached make_cohort_ce_results_ls("Australia", ...) object.
#' @param intl_all_persp_ls Cached INTL object run with perspective_priority_chr = NULL.
#' @param ingested_ls Full ingested inputs list (used only if upstream toggle requested).
#' @param run_upstream_toggles_lgl Logical; if TRUE, also runs exclude_neuromod sensitivity.
#' @return List with summary_tb, wtp_sweep_tb (NE-quadrant ICERs), and wta_rows_tb.
#' @export
make_policy_grid_ls <- function(aus_def_ls,
                                intl_all_persp_ls,
                                ingested_ls = NULL,
                                run_upstream_toggles_lgl = FALSE) {
  summarise_tb <- function(df, preset_1L_chr, cohort_1L_chr) {
    cls <- dplyr::coalesce(as.character(df$CE_Classification), "NA_Unclassified")
    tibble::tibble(
      Preset        = preset_1L_chr,
      Cohort        = cohort_1L_chr,
      Papers        = dplyr::n_distinct(df$Paper_id),
      Comparisons   = nrow(df),
      CE_n          = sum(cls == "CE"),
      Marginally_CE = sum(cls == "Marginally CE"),
      Not_CE_n      = sum(cls == "Not CE"),
      Uncertain_n   = sum(cls == "Uncertain"),
      NA_n          = sum(cls == "NA_Unclassified")
    )
  }

  intl_raw <- intl_all_persp_ls$classified_tb
  intl_hc <- update_to_filter_intl(intl_raw)
  intl_soc <- update_to_filter_intl(
    intl_raw,
    perspective_priority_chr = c("Societal", "Healthcare", "Payer",
                                 "Provider", "Unspecified_Multi_Perspective")
  )
  intl_out <- update_to_filter_intl(
    intl_raw,
    dedup_order_1L_chr = "outcome_first"
  )
  intl_keep_unk <- update_to_filter_intl(
    intl_raw,
    suppress_unknown_ce_1L_lgl = FALSE
  )

  rows_ls <- list(
    summarise_tb(aus_def_ls$classified_tb, "Baseline (Neuromod IN, Prev OUT)", "Australia"),
    summarise_tb(intl_raw, "All Perspectives (Uncollapsed)", "International"),
    summarise_tb(intl_hc, "Default: Healthcare-First + Persp-First", "International"),
    summarise_tb(intl_soc, "Sensitivity: Societal-First Collapse", "International"),
    summarise_tb(intl_out, "Sensitivity: Outcome-First Collapse", "International"),
    summarise_tb(intl_keep_unk, "Sensitivity: Keep Unknown CE Rows", "International")
  )

  if (isTRUE(run_upstream_toggles_lgl) && !is.null(ingested_ls)) {
    aus_no_nm <- make_cohort_ce_results_ls(
      "Australia", ingested_ls, exclude_neuromod_1L_lgl = TRUE, export_html_1L_lgl = FALSE
    )$classified_tb
    rows_ls[[length(rows_ls) + 1L]] <- summarise_tb(
      aus_no_nm, "Sensitivity: Exclude Neuromod", "Australia"
    )
  }

  # Separate NE-quadrant ICERs from SW-quadrant WTA ("per QALY/DALY lost") ratios
  aus_tb <- aus_def_ls$classified_tb
  txt_chr <- dplyr::coalesce(as.character(aus_tb$Final_Result_Text), "")
  is_wta <- grepl("per\\s*(qaly|daly)\\s*lost", txt_chr, ignore.case = TRUE)

  num_pool <- aus_tb |>
    dplyr::mutate(.is_wta = is_wta) |>
    dplyr::filter(
      .data$Cost_Effectiveness_Status == "Numeric",
      !is.na(.data$Outcome_Measure),
      !is.na(.data$Cost_Effectiveness_Value),
      .data$Cost_Effectiveness_Value >= 0
    )

  icer_rows <- num_pool |> dplyr::filter(!.data$.is_wta)
  wta_rows_tb <- num_pool |>
    dplyr::filter(.data$.is_wta) |>
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Author_Year", "Outcome_Measure",
      "Cost_Effectiveness_Value", "CE_Classification", "Final_Result_Text"
    )))

  # Sweep A$50k (common benchmark) plus Heatmap policy thresholds A$64k & A$96k
  wtp_sweep_tb <- dplyr::bind_rows(lapply(c(50000, 64000, 96000), function(wtp) {
    tibble::tibble(
      WTP_AUD       = wtp,
      n_ICER_rows   = nrow(icer_rows),
      Below_WTP_n   = sum(icer_rows$Cost_Effectiveness_Value <= wtp),
      Above_WTP_n   = sum(icer_rows$Cost_Effectiveness_Value > wtp),
      Pct_Below_WTP = round(100 * mean(icer_rows$Cost_Effectiveness_Value <= wtp), 1),
      n_WTA_Excl    = nrow(wta_rows_tb)
    )
  }))

  list(
    summary_tb   = dplyr::bind_rows(rows_ls),
    wtp_sweep_tb = wtp_sweep_tb,
    wta_rows_tb  = wta_rows_tb
  )
}

#' Run Pooled Cost-Effectiveness Synthesis Pipeline
#'
#' Combines Australian and international cohorts, generates divergence tables, and optionally exports report workbooks.
#'
#' @param ingested_ls Named list of ingested EAG workbook sheets and metadata.
#' @param cohort_ce_ls Named list of cohort-level cost-effectiveness result bundles produced by `make_cohort_ce_results_ls()`.
#' @param export_outputs_1L_lgl Logical scalar; whether to write pooled analysis tables and workbooks to disk.
#' @param intl_dedup_ls Optional named list of arguments forwarded to
#'   `update_to_filter_intl()` (for example, `perspective_priority_chr`,
#'   `outcome_priority_chr`, `dedup_order_1L_chr`,
#'   `suppress_unknown_ce_1L_lgl`). `NULL` uses `update_to_filter_intl()`
#'   defaults.
#'
#' @return Named list of pooled and cohort-stratified cost-effectiveness tables.
#' @export
make_pooled_ce_analysis_ls <- function(
    ingested_ls,
    cohort_ce_ls,
    export_outputs_1L_lgl = TRUE,
    intl_dedup_ls = NULL
) {
  paths_ls <- ingested_ls[["paths_ls"]]

  if (!is.null(intl_dedup_ls)) {
    if (!is.list(intl_dedup_ls) ||
        (length(intl_dedup_ls) > 0L && (is.null(names(intl_dedup_ls)) || any(!nzchar(names(intl_dedup_ls)))))) {
      stop("`intl_dedup_ls` must be a named list of arguments for `update_to_filter_intl()`, or NULL.", call. = FALSE)
    }
    if ("tb" %in% names(intl_dedup_ls)) {
      stop("Do not include `tb` in `intl_dedup_ls`; it is supplied automatically.", call. = FALSE)
    }
  }

  # 1. Harmonize both cohorts (intervention exclusions handled upstream in make_cohort_ce_results_ls())
  aus_harm_tb <- cohort_ce_ls[["aus"]][["classified_tb"]] %>%
    transform_to_harmonize_pf_taxonomy() %>%
    dplyr::mutate(Cohort = "Australia")

  intl_filt_tb <- do.call(
    update_to_filter_intl,
    c(
      list(tb = cohort_ce_ls[["intl"]][["classified_tb"]]),
      if (is.null(intl_dedup_ls)) list() else intl_dedup_ls
    )
  ) %>%
    dplyr::mutate(Cohort = "International")

  pooled_tb <- dplyr::bind_rows(aus_harm_tb, intl_filt_tb)

  # 2. All-Quality Summaries & Side-by-Side Tables
  cfg_pooled_ls <- make_vc_pipeline_config_ls(
    batch_id_1L_chr         = "pooled_aus_intl_2024aud",
    input_dir_1L_chr        = paths_ls[["input_dir_1L"]],
    output_dir_1L_chr       = paths_ls[["pooled_out_dir_1L"]],
    file_names_chr          = c(summary = "pooled_in_memory", extended = "pooled_in_memory"),
    sheet_names_chr         = c(summary = NA_character_, extended = NA_character_),
    macro_cache_path_1L_chr = paths_ls[["macro_cache_1L"]]
  )
  summary_pooled_tb <- make_ce_summary_tb(pooled_tb)
  pf_aus_ls         <- make_all_pf_summaries_ls(aus_harm_tb)
  pf_intl_ls        <- make_all_pf_summaries_ls(intl_filt_tb)
  pf_pooled_ls      <- make_all_pf_summaries_ls(pooled_tb)

  sbs_ls <- list(
    side_by_side_by_pf_cat    = make_side_by_side_pf_tb(pf_aus_ls[["by_pf_cat"]],    pf_intl_ls[["by_pf_cat"]],    pf_pooled_ls[["by_pf_cat"]],    c("PF_Category")),
    side_by_side_by_pf_subcat = make_side_by_side_pf_tb(pf_aus_ls[["by_pf_subcat"]], pf_intl_ls[["by_pf_subcat"]], pf_pooled_ls[["by_pf_subcat"]], c("PF_Category", "Sub_Category"))
  )

  # 3. High-Quality ('H') Filter & Single-Pass Intervention_Description_Code Coding
  intl_code_lookup_tb <- ingested_ls[["intl_summary_tb"]] %>%
    dplyr::mutate(
      .summary_row_id               = dplyr::row_number(),
      .paper_id_chk                 = stringr::str_squish(as.character(.data[["paper_id"]])),
      Intervention_Description_Code = transform_to_normalized_inter_desc_code(.data[["Intervention description code"]])
    ) %>%
    dplyr::select(".summary_row_id", ".paper_id_chk", "Intervention_Description_Code")

  intl_hq_coded_tb <- intl_filt_tb %>%
    dplyr::filter(get_high_quality_lgl(.data[["Quality"]])) %>%
    dplyr::select(-dplyr::any_of(c("Intervention_Description_Code", ".paper_id_chk"))) %>%
    dplyr::left_join(intl_code_lookup_tb, by = ".summary_row_id")

  stopifnot(all(intl_hq_coded_tb[["Paper_id"]] == intl_hq_coded_tb[[".paper_id_chk"]], na.rm = TRUE))
  intl_hq_coded_tb <- intl_hq_coded_tb %>%
    dplyr::select(-".paper_id_chk")

  aus_hq_coded_tb <- aus_harm_tb %>%
    dplyr::filter(get_high_quality_lgl(.data[["Quality"]])) %>%
    dplyr::mutate(
      Intervention_Description_Code = transform_aus_inter_descriptions(
        final_inter_chr = .data[["Final_Intervention"]],
        pf_cat_chr      = .data[["Class_PF_Category"]],
        spt_code_chr    = .data[["Class_SPT_Code"]]
      )
    )

  pooled_hq_coded_tb <- dplyr::bind_rows(aus_hq_coded_tb, intl_hq_coded_tb)

  # 4. High-Quality Divergence Tables (Computed Once After Both Cohorts Are Coded)
  pf_aus_hq_ls        <- make_all_pf_summaries_ls(aus_hq_coded_tb)
  pf_intl_hq_ls       <- make_all_pf_summaries_ls(intl_hq_coded_tb)
  pf_pooled_hq_ls     <- make_all_pf_summaries_ls(pooled_hq_coded_tb)
  pf_aus_tok_hq_ls    <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(aus_hq_coded_tb))
  pf_intl_tok_hq_ls   <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(intl_hq_coded_tb))
  pf_pooled_tok_hq_ls <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(pooled_hq_coded_tb))

  hq_div_ls <- list(
    divergence_by_pf_cat               = make_hq_divergence_pf_tb(pf_aus_hq_ls[["by_pf_cat"]],    pf_intl_hq_ls[["by_pf_cat"]],    pf_pooled_hq_ls[["by_pf_cat"]],    c("PF_Category")),
    divergence_by_pf_subcat            = make_hq_divergence_pf_tb(pf_aus_hq_ls[["by_pf_subcat"]], pf_intl_hq_ls[["by_pf_subcat"]], pf_pooled_hq_ls[["by_pf_subcat"]], c("PF_Category", "Sub_Category")),
    divergence_by_pf_domain_tokens     = make_hq_divergence_pf_tb(pf_aus_tok_hq_ls[["by_pf_cat"]], pf_intl_tok_hq_ls[["by_pf_cat"]], pf_pooled_tok_hq_ls[["by_pf_cat"]], c("PF_Category")),
    by_intervention_code               = make_hq_divergence_pf_tb(
      make_grouped_ce_summary_tb(aus_hq_coded_tb,    "Intervention_Description_Code"),
      make_grouped_ce_summary_tb(intl_hq_coded_tb,   "Intervention_Description_Code"),
      make_grouped_ce_summary_tb(pooled_hq_coded_tb, "Intervention_Description_Code"),
      c("Intervention_Description_Code")
    ),
    by_pf_cat_x_intervention_code      = make_hq_divergence_pf_tb(
      make_grouped_ce_summary_tb(aus_hq_coded_tb,    c("PF_Category", "Intervention_Description_Code")),
      make_grouped_ce_summary_tb(intl_hq_coded_tb,   c("PF_Category", "Intervention_Description_Code")),
      make_grouped_ce_summary_tb(pooled_hq_coded_tb, c("PF_Category", "Intervention_Description_Code")),
      c("PF_Category", "Intervention_Description_Code")
    ),
    by_pf_domain_x_intervention_code   = make_hq_divergence_pf_tb(
      make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(aus_hq_coded_tb),    c("PF_Category", "Intervention_Description_Code")),
      make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(intl_hq_coded_tb),   c("PF_Category", "Intervention_Description_Code")),
      make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(pooled_hq_coded_tb), c("PF_Category", "Intervention_Description_Code")),
      c("PF_Category", "Intervention_Description_Code")
    )
  )

  # 5. Paper-Level Robustness Check & Retention Summary
  paper_level_hq_tb <- pooled_hq_coded_tb %>%
    dplyr::mutate(Class_PF_Category = dplyr::coalesce(.data[["Class_PF_Category"]], "Unspecified")) %>%
    tidyr::separate_rows("Class_PF_Category", sep = "\\s*\\|\\s*") %>%
    dplyr::group_by(.data[["Cohort"]], .data[["Class_PF_Category"]], .data[["Paper_id"]]) %>%
    dplyr::summarise(
      Any_CE     = any(.data[["CE_Classification"]] %in% c("CE", "Marginally CE")),
      Any_Not_CE = any(.data[["CE_Classification"]] == "Not CE"),
      Paper_Verdict = dplyr::case_when(
        .data[["Any_CE"]] & !.data[["Any_Not_CE"]] ~ "CE",
        .data[["Any_Not_CE"]] & !.data[["Any_CE"]] ~ "Not CE",
        .data[["Any_CE"]] & .data[["Any_Not_CE"]]  ~ "Mixed",
        TRUE                                       ~ "Uncertain"
      ),
      .groups = "drop"
    ) %>%
    dplyr::group_by(.data[["Cohort"]], .data[["Class_PF_Category"]]) %>%
    dplyr::summarise(
      Papers        = dplyr::n(),
      Papers_CE     = sum(.data[["Paper_Verdict"]] == "CE"),
      Papers_Not_CE = sum(.data[["Paper_Verdict"]] == "Not CE"),
      Papers_Unc    = sum(.data[["Paper_Verdict"]] %in% c("Uncertain", "Mixed")),
      Pct_Papers_CE = round(100 * .data[["Papers_CE"]] / .data[["Papers"]], 1),
      .groups       = "drop"
    )

  retention_tb <- tibble::tibble(
    Cohort                  = c("Australia", "International", "Pooled"),
    All_Quality_Papers      = c(dplyr::n_distinct(aus_harm_tb[["Paper_id"]]), dplyr::n_distinct(intl_filt_tb[["Paper_id"]]), dplyr::n_distinct(pooled_tb[["Paper_id"]])),
    All_Quality_Comparisons = c(nrow(aus_harm_tb), nrow(intl_filt_tb), nrow(pooled_tb)),
    HQ_Papers               = c(dplyr::n_distinct(aus_hq_coded_tb[["Paper_id"]]), dplyr::n_distinct(intl_hq_coded_tb[["Paper_id"]]), dplyr::n_distinct(pooled_hq_coded_tb[["Paper_id"]])),
    HQ_Comparisons          = c(nrow(aus_hq_coded_tb), nrow(intl_hq_coded_tb), nrow(pooled_hq_coded_tb))
  )

  cfg_pooled_hq_ls <- cfg_pooled_ls
  cfg_pooled_hq_ls[["batch_id_1L_chr"]] <- "pooled_aus_intl_hq_2024aud"
  summary_pooled_hq_tb <- make_ce_summary_tb(pooled_hq_coded_tb)

  if (export_outputs_1L_lgl) {
    out_dir_1L <- paths_ls[["pooled_out_dir_1L"]]
    # Filtered International re-export (once)
    write_vc_pipeline_outputs(intl_filt_tb, make_ce_summary_tb(intl_filt_tb), cohort_ce_ls[["intl"]][["cfg_ls"]])
    # Pooled All-Quality & High-Quality HTML reports (once each)
    write_vc_pipeline_outputs(pooled_tb,          summary_pooled_tb,    cfg_pooled_ls)
    write_vc_pipeline_outputs(pooled_hq_coded_tb, summary_pooled_hq_tb, cfg_pooled_hq_ls)
    # Consolidated CSV exports
    write_named_csv_ls(sbs_ls,    out_dir_1L, prefix_1L = cfg_pooled_ls[["batch_id_1L_chr"]])
    write_named_csv_ls(hq_div_ls, out_dir_1L, prefix_1L = "pooled_aus_intl_hq")
    # Interactive Intervention-Code Divergence HTML
    write_hq_inter_divergence_html(
      hq_div_ls,
      file.path(out_dir_1L, "pooled_aus_intl_hq_pf_x_intervention_code_divergence.html")
    )
  }

  list(
    all_quality = list(
      cfg_ls          = cfg_pooled_ls,
      aus_tb          = aus_harm_tb,
      intl_tb         = intl_filt_tb,
      pooled_tb       = pooled_tb,
      summary_tb      = summary_pooled_tb,
      pf_summaries_ls = list(aus = pf_aus_ls, intl = pf_intl_ls, pooled = pf_pooled_ls),
      side_by_side_ls = sbs_ls
    ),
    high_quality = list(
      cfg_ls          = cfg_pooled_hq_ls,
      aus_coded_tb    = aus_hq_coded_tb,
      intl_coded_tb   = intl_hq_coded_tb,
      pooled_coded_tb = pooled_hq_coded_tb,
      summary_tb      = summary_pooled_hq_tb,
      retention_tb    = retention_tb,
      pf_summaries_ls = list(aus = pf_aus_hq_ls, intl = pf_intl_hq_ls, pooled = pf_pooled_hq_ls),
      divergence_ls   = hq_div_ls,
      paper_level_tb  = paper_level_hq_tb
    )
  )
}

#' Harmonise Costs and Cost-Effectiveness Estimates via PPP and CPI
#'
#' Converts unconverted costs and cost-effectiveness estimates to the target currency and price year while preserving verified reviewer conversions.
#'
#' @param he_pipe_ls Named list of upstream Stage 1-3 health-economic pipeline objects.
#' @param paper_conversion_tb Tibble of paper-level currency and price-year conversion factors built by `make_paper_conversion_tb()`.
#' @param extraction_scope_chr Scalar character string indicating extraction scope (`"full"` or `"ce_only"`).
#' @param target_currency_chr Scalar three-letter ISO currency code for harmonised outputs (default `"AUD"`).
#' @param target_price_year_int Integer scalar target price year for inflation and PPP harmonisation (default `2024L`).
#' @param preserve_reviewer_conversions_lgl Logical scalar; whether empirically verified reviewer price conversions should be preserved.
#' @param adjust_unconverted_costs_lgl Logical scalar; whether to apply macro PPP/CPI conversion to unconverted incremental cost estimates.
#' @param adjust_unconverted_ce_lgl Logical scalar; whether to apply macro PPP/CPI conversion to unconverted cost-effectiveness point estimates.
#' @param adjust_ce_ci_backfill_lgl Logical scalar; whether to rescale backfilled cost-effectiveness confidence intervals to match the target price year and currency.
#' @param decompose_societal_lgl Logical scalar; whether societal-perspective costs should be decomposed into healthcare and non-healthcare components prior to indexing.
#' @param allow_empirical_cross_currency_lgl Logical scalar; whether empirical reviewer conversion ratios may be reused across currencies when official macro indices are absent.
#' @param min_cpi_same_curr_dbl Numeric scalar lower bound on plausible same-currency CPI inflation ratios.
#' @param max_cpi_same_curr_dbl Numeric scalar upper bound on plausible same-currency CPI inflation ratios.
#' @param max_rel_spread_dbl Numeric scalar maximum allowable relative spread across candidate empirical conversion factors.
#' @param same_scale_tol_dbl Numeric scalar relative tolerance used to judge whether reviewer-converted and macro-converted figures are on the same order of magnitude.
#' @param soft_audit_tol_dbl Numeric scalar relative tolerance above which conversion discrepancies trigger a soft QA warning.
#' @param implausible_audit_tol_dbl Numeric scalar relative tolerance above which conversion discrepancies are flagged as implausible.
#'
#' @return Named list containing the harmonised master table, skipped rows, and conversion audit summaries.
#' @export
make_ppp_cpi_harmonised_ls <- function(
    he_pipe_ls,
    paper_conversion_tb = NULL,
    extraction_scope_chr = NULL,
    target_currency_chr = "AUD",
    target_price_year_int = 2024L,
    preserve_reviewer_conversions_lgl = TRUE,
    adjust_unconverted_costs_lgl = TRUE,
    adjust_unconverted_ce_lgl = FALSE,
    adjust_ce_ci_backfill_lgl = TRUE,
    decompose_societal_lgl = TRUE,
    allow_empirical_cross_currency_lgl = FALSE,
    min_cpi_same_curr_dbl = 0.85,
    max_cpi_same_curr_dbl = 1.80,
    max_rel_spread_dbl = 0.02,
    same_scale_tol_dbl = 0.01,
    soft_audit_tol_dbl = 0.10,
    implausible_audit_tol_dbl = 0.25
) {
  if (is.null(extraction_scope_chr)) {
    extraction_scope_chr <- if (!is.null(he_pipe_ls$kpi_tb) && "Extraction_Scope" %in% names(he_pipe_ls$kpi_tb)) {
      as.character(he_pipe_ls$kpi_tb$Extraction_Scope[1L])
    } else {
      "full"
    }
  }
  extraction_scope_chr <- match.arg(extraction_scope_chr, c("full", "ce_only"))
  is_full <- identical(extraction_scope_chr, "full")

  if (!is_full) {
    adjust_unconverted_costs_lgl <- FALSE
    decompose_societal_lgl       <- FALSE
  }

  m_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(
      .master_row_id = dplyr::row_number(),
      Paper_id       = as.character(.data$Paper_id)
    )

  n_rows   <- nrow(m_tb)
  res_col  <- intersect(c("Final_Result_Text", "Result_Text", "CE_Result_Text"), names(m_tb))[1L]
  ctry_col <- intersect(c("Country", "Study_Country", "Setting_Country"), names(m_tb))[1L]
  int_col  <- intersect(c("Final_Intervention", "Intervention"), names(m_tb))[1L]
  comp_col <- intersect(c("Final_Comparator", "Comparator"), names(m_tb))[1L]

  res_txt  <- if (!is.na(res_col))  as.character(m_tb[[res_col]])  else rep(NA_character_, n_rows)
  ctry_vec <- if (!is.na(ctry_col)) as.character(m_tb[[ctry_col]]) else rep(NA_character_, n_rows)

  norm_str  <- function(x) stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), "")))
  strip_tag <- function(x) stringr::str_squish(stringr::str_remove(dplyr::coalesce(as.character(x), ""), "^\\[[^\\]]+\\]\\s*"))
  canon_curr <- get_canonical_currency_chr
  is_dimensionless_ce <- function(x) {
    stringr::str_detect(
      norm_str(x),
      "\\b(?:roi|bcr|return\\s+on\\s+investment|benefit[-\\s]?cost\\s+ratio|probability\\s+of\\s+cost)\\b"
    )
  }
  append_flag <- function(existing, new_flag) {
    if (is.na(existing) || !nzchar(existing)) return(new_flag)
    parts <- unique(c(unlist(stringr::str_split(existing, ";\\s*")), new_flag))
    paste(parts[nzchar(parts)], collapse = "; ")
  }
  remove_flag <- function(existing, drop_flag) {
    if (is.na(existing) || !nzchar(existing)) return(NA_character_)
    parts <- setdiff(unlist(stringr::str_split(existing, ";\\s*")), drop_flag)
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0L) NA_character_ else paste(parts, collapse = "; ")
  }
  get_rel_round_uncert <- function(x) {
    if (is.na(x) || x == 0) return(0)
    ax <- abs(x)
    s  <- format(signif(ax, 12L), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
    if (stringr::str_detect(s, "\\.")) {
      dec      <- nchar(stringr::str_remove(s, "^[^.]*\\."))
      half_ulp <- 0.5 * 10^(-dec)
    } else {
      tz       <- nchar(stringr::str_extract(s, "0*$"))
      half_ulp <- if (tz >= 1L && (nchar(s) - tz) <= 2L) 0.5 * 10^tz else 0.5
    }
    half_ulp / ax
  }

  audit_reviewer_factor <- function(rev_ratio, f_track, f_alt, same_curr_lgl, extra_tol = 0) {
    if (is.na(rev_ratio)) {
      return(list(status = NA_character_, flag = NA_character_, rel_diff = NA_real_, reason = NA_character_))
    }
    if (rev_ratio <= 0) {
      return(list(
        status = "Implausible_Conversion", flag = "REVIEWER_CONVERSION_IMPLAUSIBLE",
        rel_diff = NA_real_, reason = sprintf("Sign flip between Master and Extended (ratio = %.3f)", rev_ratio)
      ))
    }

    extra_tol <- dplyr::coalesce(as.numeric(extra_tol), 0)
    refs      <- stats::na.omit(c(f_track, f_alt))

    if (length(refs) > 0L) {
      diffs          <- abs(rev_ratio - refs) / refs
      min_diff       <- min(diffs)
      best_ref       <- refs[which.min(diffs)]
      wrong_dir_infl <- same_curr_lgl && (best_ref > 1.02) && (rev_ratio < 0.99)
      wrong_dir_defl <- same_curr_lgl && (best_ref < 0.98) && (rev_ratio > 1.01)

      if (wrong_dir_infl || wrong_dir_defl) {
        return(list(
          status = "Implausible_Conversion", flag = "REVIEWER_CONVERSION_IMPLAUSIBLE",
          rel_diff = round(min_diff, 4L),
          reason = if (wrong_dir_infl) {
            sprintf("Deflated (%.3f) despite positive official inflation (%.3f)", rev_ratio, best_ref)
          } else {
            sprintf("Inflated (%.3f) despite post-target price year requiring deflation (%.3f)", rev_ratio, best_ref)
          }
        ))
      }
      if (min_diff > (implausible_audit_tol_dbl + extra_tol)) {
        return(list(
          status = "Implausible_Conversion", flag = "REVIEWER_CONVERSION_IMPLAUSIBLE",
          rel_diff = round(min_diff, 4L),
          reason = sprintf("Implied %.3f vs nearest official %.3f (%+.1f%%)", rev_ratio, best_ref, 100 * (rev_ratio / best_ref - 1))
        ))
      }
      if (min_diff > (soft_audit_tol_dbl + extra_tol)) {
        return(list(
          status = "Minor_Source_Diff", flag = "REVIEWER_CONVERSION_SOURCE_DIFF",
          rel_diff = round(min_diff, 4L),
          reason = sprintf("Implied %.3f vs nearest official %.3f (%+.1f%%; likely index/FX source difference)", rev_ratio, best_ref, 100 * (rev_ratio / best_ref - 1))
        ))
      }
      return(list(
        status = "Aligned_With_Official", flag = NA_character_,
        rel_diff = round(min_diff, 4L),
        reason = sprintf("Aligned (implied %.3f vs official %.3f)", rev_ratio, best_ref)
      ))
    }

    if (same_curr_lgl && (rev_ratio < 0.85 || rev_ratio > 2.50)) {
      return(list(
        status = "Implausible_Conversion", flag = "REVIEWER_CONVERSION_IMPLAUSIBLE",
        rel_diff = NA_real_,
        reason = sprintf("Same-currency implied factor %.3f outside plausible bounds [0.85, 2.50]", rev_ratio)
      ))
    }
    list(status = "No_Official_Benchmark", flag = NA_character_, rel_diff = NA_real_, reason = "No official benchmark available")
  }

  # 1. Detect and canonicalise source currency per paper
  ext_cost_txt_vec <- if ("Matched_Cost_Ext_Text" %in% names(m_tb)) as.character(m_tb$Matched_Cost_Ext_Text) else rep(NA_character_, n_rows)
  ext_ce_txt_vec   <- if ("Matched_CE_Ext_Text" %in% names(m_tb))   as.character(m_tb$Matched_CE_Ext_Text)   else rep(NA_character_, n_rows)

  row_src_curr <- canon_curr(dplyr::coalesce(
    get_canonical_currency_chr(get_currency_code(ext_cost_txt_vec, country_chr = ctry_vec)),
    get_canonical_currency_chr(get_currency_code(ext_ce_txt_vec, country_chr = ctry_vec))
  ))

  paper_curr_tb <- tibble::tibble(Paper_id = m_tb$Paper_id, .curr = row_src_curr) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      Detected_Source_Currency = {
        v <- unique(stats::na.omit(.data$.curr))
        if (length(v) == 0L) target_currency_chr else v[1L]
      },
      .groups = "drop"
    )

  # 2. Recover reviewer-implied CE ratios (NULL-safe for ce_only cuts)
  ext_ce_native_tb <- if (!is.null(he_pipe_ls$ext_ce_tb) && nrow(he_pipe_ls$ext_ce_tb) > 0L) {
    tmp_ce <- he_pipe_ls$ext_ce_tb %>%
      dplyr::mutate(
        Paper_id  = as.character(.data$Paper_id),
        .clean_tx = stringr::str_squish(as.character(.data$Ext_Metric_Text))
      )
    if ("Ext_Source" %in% names(tmp_ce)) dplyr::filter(tmp_ce, .data$Ext_Source == "Extended") else tmp_ce
  } else {
    tibble::tibble(
      Paper_id = character(), .clean_tx = character(), Ext_Point_Estimate = numeric(),
      Ext_Perspective = character(), Ext_Time_Horizon = character(), Ext_Outcome_Measure = character(),
      Ext_CI_Lower = numeric(), Ext_CI_Upper = numeric(),
      Ext_CI_Lower_Status = character(), Ext_CI_Upper_Status = character()
    )
  }

  qa_orig_vec <- if ("QA_Flags" %in% names(m_tb)) as.character(m_tb$QA_Flags) else rep(NA_character_, n_rows)

  row_ce_emp_ls <- lapply(seq_len(n_rows), function(i) {
    m_ce <- if ("Master_Orig_CE" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Master_Orig_CE[i])) else NA_real_
    if (is.na(m_ce) || abs(m_ce) < 1e-6) return(NULL)
    if (is_dimensionless_ce(res_txt[i]) || is_dimensionless_ce(ext_ce_txt_vec[i])) return(NULL)

    pid   <- m_tb$Paper_id[i]
    persp <- as.character(m_tb$Perspective[i])

    # A. Direct native Extended CE match
    e_ce <- NA_real_
    m_ce_clean <- strip_tag(ext_ce_txt_vec[i])
    sub_ce <- ext_ce_native_tb[ext_ce_native_tb$Paper_id == pid, , drop = FALSE]
    if (nrow(sub_ce) > 0L) {
      if (nzchar(m_ce_clean) && !stringr::str_starts(m_ce_clean, "AMBIGUOUS_TIE:")) {
        hit <- sub_ce[sub_ce$.clean_tx == m_ce_clean, , drop = FALSE]
        if (nrow(hit) >= 1L) e_ce <- suppressWarnings(as.numeric(hit$Ext_Point_Estimate[1L]))
      }
      if (is.na(e_ce)) {
        mp <- norm_str(persp)
        mh <- norm_str(m_tb$Time_Horizon[i])
        mm <- norm_str(m_tb$Outcome_Measure[i])
        cand <- sub_ce
        if (nzchar(mp) && mp != "unspecified_multi_perspective") {
          kp <- !nzchar(norm_str(cand$Ext_Perspective)) | norm_str(cand$Ext_Perspective) == mp
          if (any(kp)) cand <- cand[kp, , drop = FALSE]
        }
        if (nzchar(mh)) {
          kh <- !nzchar(norm_str(cand$Ext_Time_Horizon)) | norm_str(cand$Ext_Time_Horizon) == mh
          if (any(kh)) cand <- cand[kh, , drop = FALSE]
        }
        if (nzchar(mm) && "Ext_Outcome_Measure" %in% names(cand)) {
          km <- !nzchar(norm_str(cand$Ext_Outcome_Measure)) | norm_str(cand$Ext_Outcome_Measure) == mm
          if (any(km)) cand <- cand[km, , drop = FALSE]
        }
        if (nrow(cand) == 1L) e_ce <- suppressWarnings(as.numeric(cand$Ext_Point_Estimate[1L]))
      }
    }

    if (!is.na(e_ce) && abs(e_ce) > 1e-6) {
      return(tibble::tibble(
        .master_row_id = i, Paper_id = pid, Perspective = persp,
        Method = "Direct_CE_Ratio", Emp_Ratio = m_ce / e_ce, Extra_Tol = 0
      ))
    }

    # B. Derived ICER fallback (only meaningful when Cost & Outcome exist)
    if (!is_full) return(NULL)
    row_qa_i <- dplyr::coalesce(qa_orig_vec[i], "")
    if (stringr::str_detect(row_qa_i, "COST_MASTER_EXT_DISAGREE|OUTCOME_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI|OUTCOME_AMBIGUOUS_TIE")) {
      return(NULL)
    }

    e_cost <- if ("Ext_Matched_Cost" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i])) else NA_real_
    e_out  <- dplyr::coalesce(
      if ("Ext_Matched_Outcome" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Ext_Matched_Outcome[i])) else NA_real_,
      suppressWarnings(as.numeric(m_tb$Incremental_Outcome[i]))
    )
    if (!is.na(e_cost) && abs(e_cost) > 1e-6 && !is.na(e_out) && abs(e_out) > 1e-9) {
      r_der <- (m_ce * e_out) / e_cost
      if (!is.na(r_der)) {
        if (r_der <= 0) {
          return(tibble::tibble(
            .master_row_id = i, Paper_id = pid, Perspective = persp,
            Method = "Derived_ICER_Ratio", Emp_Ratio = r_der, Extra_Tol = 0
          ))
        }
        out_meas   <- norm_str(m_tb$Outcome_Measure[i])
        is_qaly_dy <- stringr::str_detect(out_meas, "\\b(?:qaly|daly|lyg|ly)\\b")
        rnd_uncert <- get_rel_round_uncert(e_out) + get_rel_round_uncert(e_cost)
        if ((is_qaly_dy && abs(e_out) < 0.02) || rnd_uncert > 0.10) return(NULL)

        return(tibble::tibble(
          .master_row_id = i, Paper_id = pid, Perspective = persp,
          Method = "Derived_ICER_Ratio", Emp_Ratio = r_der, Extra_Tol = rnd_uncert
        ))
      }
    }
    NULL
  })

  emp_detail_tb <- dplyr::bind_rows(row_ce_emp_ls)
  if (nrow(emp_detail_tb) == 0L) {
    emp_detail_tb <- tibble::tibble(
      .master_row_id = integer(), Paper_id = character(), Perspective = character(),
      Method = character(), Emp_Ratio = numeric(), Extra_Tol = numeric()
    )
  }

  row_ce_emp_map <- stats::setNames(emp_detail_tb$Emp_Ratio, as.character(emp_detail_tb$.master_row_id))
  row_ce_mth_map <- stats::setNames(emp_detail_tb$Method,    as.character(emp_detail_tb$.master_row_id))
  row_ce_tol_map <- stats::setNames(emp_detail_tb$Extra_Tol, as.character(emp_detail_tb$.master_row_id))

  emp_paper_tb <- emp_detail_tb %>%
    dplyr::left_join(paper_curr_tb, by = "Paper_id") %>%
    dplyr::mutate(.same_curr = .data$Detected_Source_Currency == target_currency_chr) %>%
    dplyr::filter(
      .data$Emp_Ratio > 0,
      (.data$.same_curr &
         abs(.data$Emp_Ratio - 1) > same_scale_tol_dbl &
         .data$Emp_Ratio >= min_cpi_same_curr_dbl &
         .data$Emp_Ratio <= max_cpi_same_curr_dbl) |
        (!.data$.same_curr)
    ) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      N_Emp_Pairs     = dplyr::n(),
      Emp_Methods     = paste(unique(.data$Method), collapse = "; "),
      Emp_Factor      = stats::median(.data$Emp_Ratio, na.rm = TRUE),
      Emp_Rel_Spread = if (all(is.na(.data$Emp_Ratio))) {
        NA_real_
      } else {
        (max(.data$Emp_Ratio, na.rm = TRUE) / min(.data$Emp_Ratio, na.rm = TRUE)) - 1
      },
      # Emp_Rel_Spread  = (max(.data$Emp_Ratio, na.rm = TRUE) / min(.data$Emp_Ratio, na.rm = TRUE)) - 1,
      Emp_Same_Curr   = all(.data$.same_curr),
      Emp_Factor_Safe = (.data$Emp_Rel_Spread <= max_rel_spread_dbl) &
        (.data$Emp_Same_Curr | .data$N_Emp_Pairs >= 2L | any(.data$Method == "Direct_CE_Ratio")),
      .groups         = "drop"
    )

  # 3. Normalise Tier 1 official dual-track paper_conversion_tb
  if (!is.null(paper_conversion_tb) && "Paper_id" %in% names(paper_conversion_tb)) {
    has_hc_col  <- "Health_Combined_Factor" %in% names(paper_conversion_tb)
    has_gen_col <- "General_Combined_Factor" %in% names(paper_conversion_tb)
    has_leg_col <- "Combined_Factor" %in% names(paper_conversion_tb)

    off_tb <- paper_conversion_tb %>%
      dplyr::mutate(
        Paper_id           = as.character(.data$Paper_id),
        Off_Source_Curr    = if ("Source_Currency" %in% names(paper_conversion_tb)) canon_curr(.data$Source_Currency) else NA_character_,
        Off_Price_Year     = if ("Source_Price_Year" %in% names(paper_conversion_tb)) suppressWarnings(as.integer(.data$Source_Price_Year)) else NA_integer_,
        Off_Health_Factor  = if (has_hc_col) suppressWarnings(as.numeric(.data$Health_Combined_Factor)) else if (has_leg_col) suppressWarnings(as.numeric(.data$Combined_Factor)) else NA_real_,
        Off_General_Factor = if (has_gen_col) suppressWarnings(as.numeric(.data$General_Combined_Factor)) else if (has_leg_col) suppressWarnings(as.numeric(.data$Combined_Factor)) else NA_real_
      ) %>%
      dplyr::select("Paper_id", "Off_Source_Curr", "Off_Price_Year", "Off_Health_Factor", "Off_General_Factor") %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  } else {
    off_tb <- tibble::tibble(
      Paper_id = character(), Off_Source_Curr = character(), Off_Price_Year = integer(),
      Off_Health_Factor = numeric(), Off_General_Factor = numeric()
    )
  }

  paper_factors_tb <- tibble::tibble(Paper_id = unique(m_tb$Paper_id)) %>%
    dplyr::left_join(paper_curr_tb, by = "Paper_id") %>%
    dplyr::left_join(off_tb, by = "Paper_id") %>%
    dplyr::left_join(emp_paper_tb, by = "Paper_id") %>%
    dplyr::mutate(
      Source_Currency = canon_curr(dplyr::coalesce(.data$Off_Source_Curr, .data$Detected_Source_Currency)),
      Target_Currency = target_currency_chr,
      Conversion_Type = dplyr::if_else(.data$Source_Currency != target_currency_chr, "PPP_and_CPI", "CPI_Only"),
      Has_Official    = !is.na(.data$Off_Health_Factor) | !is.na(.data$Off_General_Factor),
      Conversion_Factor_Source = dplyr::case_when(
        .data$Has_Official ~ "Official_PPP_CPI",
        .data$Conversion_Type == "PPP_and_CPI" & !allow_empirical_cross_currency_lgl ~ "Pending_Official_PPP_CPI",
        .data$Conversion_Type == "PPP_and_CPI" & dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Empirical_Cross_Currency_CE_Ratio",
        .data$Conversion_Type == "CPI_Only" & dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Empirical_Paper_CE_Ratio",
        !is.na(.data$Emp_Factor) & !dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Inconsistent_Skipped",
        TRUE ~ "None"
      ),
      Safe_Health_Factor = dplyr::case_when(
        .data$Conversion_Factor_Source == "Official_PPP_CPI" ~ dplyr::coalesce(.data$Off_Health_Factor, .data$Off_General_Factor),
        .data$Conversion_Factor_Source %in% c("Empirical_Paper_CE_Ratio", "Empirical_Cross_Currency_CE_Ratio") ~ .data$Emp_Factor,
        TRUE ~ NA_real_
      ),
      Safe_General_Factor = dplyr::case_when(
        .data$Conversion_Factor_Source == "Official_PPP_CPI" ~ dplyr::coalesce(.data$Off_General_Factor, .data$Off_Health_Factor),
        .data$Conversion_Factor_Source %in% c("Empirical_Paper_CE_Ratio", "Empirical_Cross_Currency_CE_Ratio") ~ .data$Emp_Factor,
        TRUE ~ NA_real_
      )
    )

  hc_fac_map   <- stats::setNames(paper_factors_tb$Safe_Health_Factor, paper_factors_tb$Paper_id)
  gen_fac_map  <- stats::setNames(paper_factors_tb$Safe_General_Factor, paper_factors_tb$Paper_id)
  off_hc_map   <- stats::setNames(paper_factors_tb$Off_Health_Factor, paper_factors_tb$Paper_id)
  off_gen_map  <- stats::setNames(paper_factors_tb$Off_General_Factor, paper_factors_tb$Paper_id)
  emp_fac_map  <- stats::setNames(paper_factors_tb$Emp_Factor, paper_factors_tb$Paper_id)
  emp_safe_map <- stats::setNames(dplyr::coalesce(paper_factors_tb$Emp_Factor_Safe, FALSE), paper_factors_tb$Paper_id)
  src_map      <- stats::setNames(paper_factors_tb$Conversion_Factor_Source, paper_factors_tb$Paper_id)
  type_map     <- stats::setNames(paper_factors_tb$Conversion_Type, paper_factors_tb$Paper_id)
  curr_map     <- stats::setNames(paper_factors_tb$Source_Currency, paper_factors_tb$Paper_id)

  ext_cost_lookup_tb <- if (!is.null(he_pipe_ls$ext_cost_out_tb) && nrow(he_pipe_ls$ext_cost_out_tb) > 0L) {
    he_pipe_ls$ext_cost_out_tb %>%
      dplyr::filter(.data$Metric_Type == "Incremental_Cost") %>%
      dplyr::mutate(
        Paper_id  = as.character(.data$Paper_id),
        .clean_tx = stringr::str_squish(as.character(.data$Ext_Metric_Text))
      )
  } else {
    tibble::tibble(
      Paper_id = character(), .clean_tx = character(),
      Ext_CI_Lower = numeric(), Ext_CI_Upper = numeric(),
      Ext_CI_Lower_Status = character(), Ext_CI_Upper_Status = character()
    )
  }

  tuple_key_vec <- paste(
    m_tb$Paper_id,
    if (!is.na(int_col)) norm_str(m_tb[[int_col]]) else "",
    if (!is.na(comp_col)) norm_str(m_tb[[comp_col]]) else "",
    norm_str(m_tb$Time_Horizon),
    norm_str(m_tb$Outcome_Measure),
    sep = "||"
  )

  native_cost_vec <- vapply(seq_len(n_rows), function(i) {
    ec <- if ("Ext_Matched_Cost" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i])) else NA_real_
    mc <- suppressWarnings(as.numeric(m_tb$Incremental_Cost[i]))
    if (!is.na(ec)) return(ec)
    if (!is.na(mc)) return(mc)
    NA_real_
  }, numeric(1L))

  # 4. Snapshot pre-conversion columns BEFORE mutating
  m_tb <- m_tb %>%
    dplyr::mutate(
      Source_Currency                   = unname(curr_map[.data$Paper_id]),
      Target_Currency                   = target_currency_chr,
      Target_Price_Year                 = as.integer(target_price_year_int),
      Conversion_Type                   = unname(type_map[.data$Paper_id]),
      Conversion_Index_Track            = NA_character_,
      Conversion_Factor_Applied         = NA_real_,
      Conversion_Factor_Source          = unname(src_map[.data$Paper_id]),
      Reviewer_Conversion_Status        = NA_character_,
      Societal_Decomposition_Method     = NA_character_,
      Societal_Subtracted_Perspective   = NA_character_,
      Societal_HC_Component_Pre_Conv    = NA_real_,
      Societal_NonHC_Component_Pre_Conv = NA_real_,
      Cost_Pre_Conversion               = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      Cost_CI_Lower_Pre_Conversion      = suppressWarnings(as.numeric(.data$Cost_CI_Lower)),
      Cost_CI_Upper_Pre_Conversion      = suppressWarnings(as.numeric(.data$Cost_CI_Upper)),
      CE_Pre_Conversion                 = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      CE_CI_Lower_Pre_Conversion        = suppressWarnings(as.numeric(.data$CE_CI_Lower)),
      CE_CI_Upper_Pre_Conversion        = suppressWarnings(as.numeric(.data$CE_CI_Upper)),
      Cost_Harmonised_Lgl               = FALSE,
      CE_Harmonised_Lgl                 = FALSE,
      CE_CI_Harmonised_Lgl              = FALSE,
      Harmonisation_Flag                = NA_character_
    )

  qa_vec     <- qa_orig_vec
  skipped_ls <- list()
  audit_ls   <- list()

  # 5. Row-by-row: Audit reviewer conversions + Harmonise unconverted rows
  for (i in seq_len(n_rows)) {
    pid      <- m_tb$Paper_id[i]
    f_hc     <- unname(hc_fac_map[pid])
    f_gen    <- unname(gen_fac_map[pid])
    off_hc   <- unname(off_hc_map[pid])
    off_gen  <- unname(off_gen_map[pid])
    fac_src  <- unname(src_map[pid])
    conv_typ <- unname(type_map[pid])
    src_curr <- unname(curr_map[pid])
    same_cur <- !is.na(src_curr) && (src_curr == target_currency_chr)
    persp    <- dplyr::coalesce(as.character(m_tb$Perspective[i]), "")
    row_qa   <- dplyr::coalesce(qa_vec[i], "")
    row_flgs <- character()

    is_hc_persp  <- persp %in% c("Healthcare", "Payer")
    is_soc_persp <- persp == "Societal"
    row_fac      <- if (is_hc_persp) f_hc else f_gen
    row_off_trk  <- if (is_hc_persp) off_hc else off_gen
    row_off_alt  <- if (is_hc_persp) off_gen else off_hc
    row_track    <- if (is_hc_persp) "Health_PPP_CPI" else "General_GDP_CPI"

    # --- A. CE point estimate: audit reviewer conversions; optionally harmonise unconverted CE ---
    ce_is_dimless <- is_dimensionless_ce(ext_ce_txt_vec[i]) || is_dimensionless_ce(res_txt[i])
    ce_is_qual    <- dplyr::coalesce(as.character(m_tb$Cost_Effectiveness_Status[i]), "") %in% c("Dominant", "Dominated", "Similar")
    row_ce_ratio  <- unname(row_ce_emp_map[as.character(i)])
    row_ce_mth    <- unname(row_ce_mth_map[as.character(i)])
    row_ce_tol    <- dplyr::coalesce(unname(row_ce_tol_map[as.character(i)]), 0)
    ce_already_converted <- !is.na(row_ce_ratio) && abs(row_ce_ratio - 1) > same_scale_tol_dbl

    if (ce_already_converted) {
      aud_ce <- audit_reviewer_factor(row_ce_ratio, row_off_trk, row_off_alt, same_cur, extra_tol = row_ce_tol)
      m_tb$Reviewer_Conversion_Status[i] <- aud_ce$status
      if (!is.na(aud_ce$flag)) qa_vec[i] <- append_flag(qa_vec[i], aud_ce$flag)
      row_flgs <- c(row_flgs, "CE_PRESERVED_REVIEWER_CONVERSION")
      audit_ls[[length(audit_ls) + 1L]] <- tibble::tibble(
        Paper_id = pid, Perspective = persp, Time_Horizon = as.character(m_tb$Time_Horizon[i]),
        Outcome_Measure = as.character(m_tb$Outcome_Measure[i]),
        Metric = "CE", Ratio_Method = row_ce_mth, Source_Currency = src_curr,
        Reviewer_Implied_Factor = round(row_ce_ratio, 4L),
        Official_Track_Factor = round(row_off_trk, 4L),
        Official_Alt_Factor = round(row_off_alt, 4L),
        Min_Rel_Diff = aud_ce$rel_diff,
        Audit_Status = aud_ce$status,
        Audit_Reason = aud_ce$reason
      )
    } else if (isTRUE(adjust_unconverted_ce_lgl) && !ce_is_dimless && !ce_is_qual) {
      ce_pt_src <- if ("CE_Point_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$CE_Point_Source[i]), "") else ""
      ext_ce_pt <- if ("Ext_Matched_CE" %in% names(m_tb))  suppressWarnings(as.numeric(m_tb$Ext_Matched_CE[i]))       else NA_real_
      has_ce_disagree <- stringr::str_detect(row_qa, "CE_MASTER_EXT_DISAGREE|CE_POINT_OUTSIDE_CI")

      can_unlock_ce <- is.na(m_tb$CE_Pre_Conversion[i]) && !is.na(ext_ce_pt) &&
        !is.na(row_fac) && fac_src %in% c("Official_PPP_CPI", "Empirical_Cross_Currency_CE_Ratio")
      raw_ce_pt <- if (can_unlock_ce) ext_ce_pt else m_tb$CE_Pre_Conversion[i]

      if (!is.na(raw_ce_pt) && !has_ce_disagree && !is.na(row_fac) && abs(row_fac - 1) > same_scale_tol_dbl) {
        ce_on_study_year <- can_unlock_ce ||
          (ce_pt_src == "Extended_Backfill") ||
          (!is.na(ext_ce_pt) && abs(ext_ce_pt) > 1e-6 && abs((raw_ce_pt / ext_ce_pt) - 1) <= same_scale_tol_dbl) ||
          (is.na(ext_ce_pt) && fac_src == "Official_PPP_CPI")

        if (ce_on_study_year) {
          m_tb$CE_Pre_Conversion[i]         <- raw_ce_pt
          m_tb$Cost_Effectiveness_Value[i]  <- round(raw_ce_pt * row_fac, 2L)
          m_tb$CE_Harmonised_Lgl[i]         <- TRUE
          m_tb$Conversion_Index_Track[i]    <- row_track
          m_tb$Conversion_Factor_Applied[i] <- round(row_fac, 4L)
          if (can_unlock_ce) m_tb$CE_Point_Source[i] <- paste0("Extended_Backfill_", conv_typ)
          row_flgs <- c(row_flgs, paste0("CE_PT_", toupper(row_track)))

          if (can_unlock_ce && nrow(ext_ce_native_tb) > 0L) {
            ce_hit <- ext_ce_native_tb[
              ext_ce_native_tb$Paper_id == pid & ext_ce_native_tb$.clean_tx == strip_tag(ext_ce_txt_vec[i]),
              , drop = FALSE
            ]
            if (nrow(ce_hit) >= 1L &&
                identical(as.character(ce_hit$Ext_CI_Lower_Status[1L]), "Numeric") &&
                identical(as.character(ce_hit$Ext_CI_Upper_Status[1L]), "Numeric")) {
              m_tb$CE_CI_Lower_Pre_Conversion[i] <- as.numeric(ce_hit$Ext_CI_Lower[1L])
              m_tb$CE_CI_Upper_Pre_Conversion[i] <- as.numeric(ce_hit$Ext_CI_Upper[1L])
              m_tb$CE_CI_Lower_Status[i]         <- "Numeric"
              m_tb$CE_CI_Upper_Status[i]         <- "Numeric"
            }
          }
        }
      }
    }

    # --- B. Cost: Preserve if reviewer-converted; convert if unconverted (full mode only) ---
    cost_pt_src <- if ("Cost_Point_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$Cost_Point_Source[i]), "") else ""
    # --- Replace lines [520:536] (detect QA_Override + stop reading stale Master_Orig_Cost) ---
    is_qa_override <- identical(cost_pt_src, "QA_Override")
    override_scale <- if (is_qa_override && "Cost_Override_Scale" %in% names(m_tb)) {
      tolower(dplyr::coalesce(as.character(m_tb$Cost_Override_Scale[i]), ""))
    } else {
      ""
    }

    m_orig_cost <- if ("Master_Orig_Cost" %in% names(m_tb)) {
      suppressWarnings(as.numeric(m_tb$Master_Orig_Cost[i]))
    } else {
      NA_real_
    }
    ext_c_pt <- if ("Ext_Matched_Cost" %in% names(m_tb)) {
      suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i]))
    } else {
      NA_real_
    }
    has_cost_disagree <- stringr::str_detect(row_qa, "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI")
    cost_rev_ratio <- if (!is.na(m_orig_cost) && !is.na(ext_c_pt) && abs(ext_c_pt) > 1e-06) {
      m_orig_cost / ext_c_pt
    } else {
      NA_real_
    }
    cost_already_converted <- !is_qa_override && !has_cost_disagree &&
      !is.na(cost_rev_ratio) && cost_rev_ratio > 0 &&
      abs(cost_rev_ratio - 1) > same_scale_tol_dbl

    if (is_qa_override && identical(override_scale, "target_year")) {
      row_flgs <- c(row_flgs, "COST_QA_OVERRIDE_TARGET_YEAR")
    } else if (is_full && cost_already_converted && isTRUE(preserve_reviewer_conversions_lgl)) {
      aud_c <- audit_reviewer_factor(cost_rev_ratio, row_off_trk, row_off_alt, same_cur, extra_tol = 0)
      if (is.na(m_tb$Reviewer_Conversion_Status[i])) m_tb$Reviewer_Conversion_Status[i] <- aud_c$status
      if (!is.na(aud_c$flag)) qa_vec[i] <- append_flag(qa_vec[i], aud_c$flag)
      row_flgs <- c(row_flgs, "COST_PRESERVED_REVIEWER_CONVERSION")

      audit_ls[[length(audit_ls) + 1L]] <- tibble::tibble(
        Paper_id = pid, Perspective = persp, Time_Horizon = as.character(m_tb$Time_Horizon[i]),
        Outcome_Measure = as.character(m_tb$Outcome_Measure[i]),
        Metric = "Cost", Ratio_Method = "Direct_Cost_Ratio", Source_Currency = src_curr,
        Reviewer_Implied_Factor = round(cost_rev_ratio, 4L),
        Official_Track_Factor = round(row_off_trk, 4L),
        Official_Alt_Factor = round(row_off_alt, 4L),
        Min_Rel_Diff = aud_c$rel_diff,
        Audit_Status = aud_c$status,
        Audit_Reason = aud_c$reason
      )
    } else if (isTRUE(adjust_unconverted_costs_lgl)) {
      can_unlock_blocked <- is.na(m_tb$Cost_Pre_Conversion[i]) && !is.na(ext_c_pt) &&
        !is.na(row_fac) &&
        fac_src %in% c("Official_PPP_CPI", "Empirical_Cross_Currency_CE_Ratio")

      raw_pt <- if (can_unlock_blocked) ext_c_pt else m_tb$Cost_Pre_Conversion[i]
      raw_lo <- m_tb$Cost_CI_Lower_Pre_Conversion[i]
      raw_hi <- m_tb$Cost_CI_Upper_Pre_Conversion[i]
      has_ci <- identical(as.character(m_tb$Cost_CI_Lower_Status[i]), "Numeric") &&
        identical(as.character(m_tb$Cost_CI_Upper_Status[i]), "Numeric")

      if (can_unlock_blocked && nrow(ext_cost_lookup_tb) > 0L) {
        c_hit <- ext_cost_lookup_tb[
          ext_cost_lookup_tb$Paper_id == pid & ext_cost_lookup_tb$.clean_tx == strip_tag(ext_cost_txt_vec[i]),
          , drop = FALSE
        ]
        if (nrow(c_hit) >= 1L &&
            identical(as.character(c_hit$Ext_CI_Lower_Status[1L]), "Numeric") &&
            identical(as.character(c_hit$Ext_CI_Upper_Status[1L]), "Numeric")) {
          raw_lo <- as.numeric(c_hit$Ext_CI_Lower[1L])
          raw_hi <- as.numeric(c_hit$Ext_CI_Upper[1L])
          has_ci <- TRUE
        }
      }

      if (!is.na(raw_pt)) {
        cost_sign_ok <- is_qa_override || is.na(ext_c_pt) || (raw_pt * ext_c_pt >= 0)
        cost_on_study_year <- can_unlock_blocked ||
          (cost_pt_src == "Extended_Backfill") ||
          (is_qa_override && identical(override_scale, "study_year")) ||
          (!is.na(ext_c_pt) && abs(ext_c_pt) > 1e-06 &&
             abs((raw_pt / ext_c_pt) - 1) <= same_scale_tol_dbl) ||
          (is.na(ext_c_pt) && fac_src == "Official_PPP_CPI" &&
             !isTRUE(preserve_reviewer_conversions_lgl))
        cost_blocked <- has_cost_disagree || !cost_sign_ok

        if (!is.na(row_fac) && cost_on_study_year && !cost_blocked) {
          m_tb$Cost_Pre_Conversion[i] <- raw_pt
          if (has_ci) {
            m_tb$Cost_CI_Lower_Pre_Conversion[i] <- raw_lo
            m_tb$Cost_CI_Upper_Pre_Conversion[i] <- raw_hi
          }

          did_decompose <- FALSE
          if (isTRUE(decompose_societal_lgl) && is_soc_persp && !is.na(f_hc) && !is.na(f_gen)) {
            peer_idx <- which(
              tuple_key_vec == tuple_key_vec[i] &
                seq_len(n_rows) != i &
                !is.na(native_cost_vec) &
                !stringr::str_detect(dplyr::coalesce(qa_orig_vec, ""), "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI")
            )
            hc_peers    <- peer_idx[m_tb$Perspective[peer_idx] == "Healthcare"]
            payer_peers <- peer_idx[m_tb$Perspective[peer_idx] == "Payer"]
            chosen_peer <- if (length(hc_peers) >= 1L) hc_peers[1L] else if (length(payer_peers) >= 1L) payer_peers[1L] else NA_integer_

            if (!is.na(chosen_peer)) {
              hc_comp    <- native_cost_vec[chosen_peer]
              nonhc_comp <- raw_pt - hc_comp
              adj_pt     <- round((hc_comp * f_hc) + (nonhc_comp * f_gen), 2L)

              m_tb$Incremental_Cost[i]                  <- adj_pt
              m_tb$Conversion_Index_Track[i]            <- "Societal_Decomposed_Health_Plus_General"
              m_tb$Societal_Decomposition_Method[i]     <- "Decomposed_HC_Plus_NonHC"
              m_tb$Societal_Subtracted_Perspective[i]   <- as.character(m_tb$Perspective[chosen_peer])
              m_tb$Societal_HC_Component_Pre_Conv[i]    <- hc_comp
              m_tb$Societal_NonHC_Component_Pre_Conv[i] <- nonhc_comp
              m_tb$Conversion_Factor_Applied[i]         <- if (abs(raw_pt) > 1e-6 && (hc_comp * nonhc_comp >= 0)) round(adj_pt / raw_pt, 4L) else round(f_gen, 4L)
              m_tb$Cost_Harmonised_Lgl[i]               <- TRUE
              if (can_unlock_blocked) m_tb$Cost_Point_Source[i] <- paste0("Extended_Backfill_", conv_typ)
              row_flgs <- c(row_flgs, paste0("COST_PT_SOCIETAL_DECOMPOSED_", toupper(conv_typ)))

              if (has_ci) {
                same_sign_comps <- (hc_comp * nonhc_comp) >= 0
                ci_fac <- if (same_sign_comps && abs(raw_pt) > 1e-6) (adj_pt / raw_pt) else f_gen
                adj_lo <- round(raw_lo * ci_fac, 2L)
                adj_hi <- round(raw_hi * ci_fac, 2L)
                if (isTRUE(validate_point_in_ci_lgl(adj_pt, adj_lo, adj_hi, "Numeric", "Numeric", tol_abs_dbl = 1, tol_rel_dbl = 0.01))) {
                  m_tb$Cost_CI_Lower[i]        <- adj_lo
                  m_tb$Cost_CI_Upper[i]        <- adj_hi
                  m_tb$Cost_CI_Lower_Status[i] <- "Numeric"
                  m_tb$Cost_CI_Upper_Status[i] <- "Numeric"
                  if (can_unlock_blocked) m_tb$Cost_CI_Source[i] <- paste0("Extended_Backfill_", conv_typ)
                  row_flgs <- c(row_flgs, if (same_sign_comps) "SOCIETAL_CI_BLENDED_FACTOR" else "SOCIETAL_CI_APPROX_GENERAL_INDEX")
                } else {
                  qa_vec[i] <- append_flag(qa_vec[i], "SOCIETAL_CI_DECOMPOSITION_UNSAFE")
                }
              }
              did_decompose <- TRUE
            }
          }

          if (!did_decompose) {
            m_tb$Incremental_Cost[i]          <- round(raw_pt * row_fac, 2L)
            m_tb$Conversion_Index_Track[i]    <- row_track
            m_tb$Conversion_Factor_Applied[i] <- round(row_fac, 4L)
            m_tb$Cost_Harmonised_Lgl[i]       <- TRUE
            if (is_soc_persp) m_tb$Societal_Decomposition_Method[i] <- "Total_Societal_General_Index"
            if (can_unlock_blocked) m_tb$Cost_Point_Source[i] <- paste0("Extended_Backfill_", conv_typ)
            row_flgs <- c(row_flgs, paste0("COST_PT_", toupper(row_track)))

            if (has_ci) {
              m_tb$Cost_CI_Lower[i]        <- round(raw_lo * row_fac, 2L)
              m_tb$Cost_CI_Upper[i]        <- round(raw_hi * row_fac, 2L)
              m_tb$Cost_CI_Lower_Status[i] <- "Numeric"
              m_tb$Cost_CI_Upper_Status[i] <- "Numeric"
              if (can_unlock_blocked) m_tb$Cost_CI_Source[i] <- paste0("Extended_Backfill_", conv_typ)
              row_flgs <- c(row_flgs, paste0("COST_CI_", toupper(row_track)))
            }
          }

          if (can_unlock_blocked && stringr::str_detect(dplyr::coalesce(qa_vec[i], ""), "NON_AUD_CURRENCY")) {
            qa_vec[i] <- remove_flag(qa_vec[i], "NON_AUD_CURRENCY")
          }
        } else if (fac_src %in% c("Inconsistent_Skipped", "Pending_Official_PPP_CPI") && cost_on_study_year && !cost_blocked) {
          skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
            Paper_id = pid, Metric = "Cost", Perspective = persp,
            Source_Currency = src_curr, Reason = fac_src, Pre_Conversion_Pt = raw_pt
          )
        } else if (!cost_on_study_year && !cost_blocked) {
          skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
            Paper_id          = pid,
            Metric            = "Cost",
            Perspective       = persp,
            Source_Currency   = src_curr,
            Reason            = if (is_qa_override) "QA_Override_Scale_Unspecified" else "Cost_Not_On_Study_Year",
            Pre_Conversion_Pt = raw_pt
          )
        }
      }
    }
    ce_ci_src     <- if ("CE_CI_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$CE_CI_Source[i]), "") else ""
    has_num_ce_ci <- identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") ||
      identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric")

    ce_ci_needs_align <- (isTRUE(adjust_ce_ci_backfill_lgl) && ce_ci_src == "Extended_Backfill" &&
                            !is.na(row_ce_ratio) && row_ce_ratio > 0 && abs(row_ce_ratio - 1) > same_scale_tol_dbl) ||
      isTRUE(m_tb$CE_Harmonised_Lgl[i])

    if (has_num_ce_ci && !ce_is_dimless && ce_ci_needs_align) {
      rev_status  <- dplyr::coalesce(m_tb$Reviewer_Conversion_Status[i], "")
      use_rev_fac <- !isTRUE(m_tb$CE_Harmonised_Lgl[i]) &&
        isTRUE(preserve_reviewer_conversions_lgl) &&
        isTRUE(unname(emp_safe_map[pid])) &&
        rev_status != "Implausible_Conversion"
      ce_ci_fac   <- if (use_rev_fac) unname(emp_fac_map[pid]) else row_fac
      m_ce_pt     <- suppressWarnings(as.numeric(m_tb$Cost_Effectiveness_Value[i]))

      if (!is.na(ce_ci_fac)) {
        new_lo <- if (identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") && !is.na(m_tb$CE_CI_Lower_Pre_Conversion[i])) {
          round(m_tb$CE_CI_Lower_Pre_Conversion[i] * ce_ci_fac, 2L)
        } else {
          m_tb$CE_CI_Lower[i]
        }
        new_hi <- if (identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric") && !is.na(m_tb$CE_CI_Upper_Pre_Conversion[i])) {
          round(m_tb$CE_CI_Upper_Pre_Conversion[i] * ce_ci_fac, 2L)
        } else {
          m_tb$CE_CI_Upper[i]
        }

        pt_brackets <- isTRUE(validate_point_in_ci_lgl(
          pt_num      = m_ce_pt,
          lo_num      = new_lo,
          hi_num      = new_hi,
          lo_st       = as.character(m_tb$CE_CI_Lower_Status[i]),
          hi_st       = as.character(m_tb$CE_CI_Upper_Status[i]),
          tol_abs_dbl = 1,
          tol_rel_dbl = 0.01
        ))

        if (pt_brackets) {
          m_tb$CE_CI_Lower[i]          <- new_lo
          m_tb$CE_CI_Upper[i]          <- new_hi
          m_tb$CE_CI_Source[i]         <- if (use_rev_fac) "Extended_Backfill_Reviewer_Scale" else paste0(ifelse(nzchar(ce_ci_src), ce_ci_src, "Extended_Backfill"), "_", conv_typ)
          m_tb$CE_CI_Harmonised_Lgl[i] <- TRUE
          if (is.na(m_tb$Conversion_Factor_Applied[i])) m_tb$Conversion_Factor_Applied[i] <- round(ce_ci_fac, 4L)
          if (is.na(m_tb$Conversion_Index_Track[i]))    m_tb$Conversion_Index_Track[i]    <- if (use_rev_fac) "Reviewer_Matched_CE_Scale" else row_track
          row_flgs <- c(row_flgs, if (use_rev_fac) "CE_CI_ALIGNED_TO_REVIEWER_SCALE" else paste0("CE_CI_", toupper(row_track)))
        } else {
          qa_vec[i] <- append_flag(qa_vec[i], "CE_CI_CONVERSION_FAILED_BRACKET")
          skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
            Paper_id = pid, Metric = "CE_CI", Perspective = persp,
            Source_Currency = src_curr, Reason = "Scaled CI failed point-inside-CI bracket test", Pre_Conversion_Pt = m_ce_pt
          )
        }
      }
    }

    if (length(row_flgs) > 0L) {
      m_tb$Harmonisation_Flag[i] <- paste(unique(row_flgs), collapse = "; ")
    }
  }

  m_tb$QA_Flags <- qa_vec

  # 6. Build conversion_audit_tb & scope-aware KPI summaries
  conversion_audit_tb <- if (length(audit_ls) > 0L) {
    dplyr::bind_rows(audit_ls) %>%
      dplyr::arrange(
        factor(.data$Audit_Status, levels = c("Implausible_Conversion", "Minor_Source_Diff", "No_Official_Benchmark", "Aligned_With_Official")),
        .data$Paper_id
      )
  } else {
    tibble::tibble(
      Paper_id = character(), Perspective = character(), Time_Horizon = character(), Outcome_Measure = character(),
      Metric = character(), Ratio_Method = character(), Source_Currency = character(),
      Reviewer_Implied_Factor = numeric(), Official_Track_Factor = numeric(), Official_Alt_Factor = numeric(),
      Min_Rel_Diff = numeric(), Audit_Status = character(), Audit_Reason = character()
    )
  }

  non_empty_flags <- qa_vec[!is.na(qa_vec) & nzchar(qa_vec)]
  qa_summary_tb <- if (length(non_empty_flags) == 0L) {
    tibble::tibble(QA_Flags = character(), n = integer())
  } else {
    tibble::tibble(QA_Flags = unlist(stringr::str_split(non_empty_flags, ";\\s*"))) %>%
      dplyr::count(.data$QA_Flags, sort = TRUE)
  }

  refreshed_kpi_tb <- tibble::tibble(
    Extraction_Scope       = extraction_scope_chr,
    Total_Rows             = n_rows,
    Total_Papers           = dplyr::n_distinct(m_tb$Paper_id),
    Cost_Point_Coverage    = if (is_full) round(100 * mean(!is.na(m_tb$Incremental_Cost)), 1L) else NA_real_,
    Cost_CI_Coverage       = if (is_full) round(100 * mean(!is.na(m_tb$Cost_CI_Lower_Status)), 1L) else NA_real_,
    Outcome_Point_Coverage = if (is_full) round(100 * mean(!is.na(m_tb$Incremental_Outcome)), 1L) else NA_real_,
    Outcome_CI_Coverage    = if (is_full) round(100 * mean(!is.na(m_tb$Outcome_CI_Lower_Status)), 1L) else NA_real_,
    CE_Point_Coverage      = round(100 * mean(!is.na(m_tb$Cost_Effectiveness_Value) |
                                                dplyr::coalesce(m_tb$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated", "Similar")), 1L),
    CE_CI_Coverage         = round(100 * mean(!is.na(m_tb$CE_CI_Lower_Status)), 1L),
    CE_CI_Backfilled_N = sum(stringr::str_detect(
      dplyr::coalesce(m_tb$CE_CI_Source, ""), "^(?:Extended|Summary)_Backfill"
    )),
    Flagged_Rows           = length(non_empty_flags),
    Unmatched_Ext_Items    = if (!is.null(he_pipe_ls$unmatched_ext_tb)) nrow(he_pipe_ls$unmatched_ext_tb) else NA_integer_
  )

  harmonised_changes_tb <- m_tb %>%
    dplyr::filter(.data$Cost_Harmonised_Lgl | .data$CE_Harmonised_Lgl | .data$CE_CI_Harmonised_Lgl) %>%
    dplyr::select(
      dplyr::any_of(c(
        "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
        "Source_Currency", "Target_Currency", "Conversion_Index_Track",
        "Societal_Decomposition_Method", "Societal_HC_Component_Pre_Conv", "Societal_NonHC_Component_Pre_Conv",
        "Conversion_Factor_Applied", "Conversion_Factor_Source", "Harmonisation_Flag",
        "Cost_Pre_Conversion", "Incremental_Cost",
        "Cost_CI_Lower_Pre_Conversion", "Cost_CI_Upper_Pre_Conversion", "Cost_CI_Lower", "Cost_CI_Upper",
        "CE_Pre_Conversion", "Cost_Effectiveness_Value",
        "CE_CI_Lower_Pre_Conversion", "CE_CI_Upper_Pre_Conversion", "CE_CI_Lower", "CE_CI_Upper"
      ))
    )

  harmonised_skipped_tb <- if (length(skipped_ls) > 0L) {
    dplyr::bind_rows(skipped_ls)
  } else {
    tibble::tibble(
      Paper_id = character(), Metric = character(), Perspective = character(),
      Source_Currency = character(), Reason = character(), Pre_Conversion_Pt = numeric()
    )
  }

  out_ls <- he_pipe_ls
  out_ls$master_ci_tb          <- dplyr::select(m_tb, -".master_row_id")
  out_ls$qa_summary_tb         <- qa_summary_tb
  out_ls$kpi_tb                <- refreshed_kpi_tb
  out_ls$conversion_factors_tb <- paper_factors_tb
  out_ls$conversion_audit_tb   <- conversion_audit_tb
  out_ls$harmonised_changes_tb <- harmonised_changes_tb
  out_ls$harmonised_skipped_tb <- harmonised_skipped_tb
  out_ls
}

#' Assemble Clean Stage 1 Reporting Master Table
#'
#' Joins deduplicated evaluation units with paper metadata and orders columns into the canonical reporting schema.
#'
#' @param master_candidate_tb Tibble of deduplicated candidate comparisons ready for metadata attachment.
#' @param paper_metadata_tb Tibble of deduplicated study-level metadata keyed by `Paper_id`.
#' @param grain_cols_chr Character vector of column names defining the primary analytic comparison grain.
#'
#' @return Tibble structured according to the canonical Stage 1 reporting master schema.
#' @export
make_reporting_master_tb <- function(
    master_candidate_tb,
    paper_metadata_tb,
    grain_cols_chr
) {
  has_row_id   <- ".summary_row_id" %in% names(master_candidate_tb)
  has_item_nbr <- "CE_Item_Nbr" %in% names(master_candidate_tb)
  has_ce_prob  <- "CE_Probability" %in% names(master_candidate_tb)
  has_ce_wtp   <- "CE_Prob_WTP" %in% names(master_candidate_tb)

  out_tb <- master_candidate_tb %>%
    dplyr::left_join(paper_metadata_tb, by = "Paper_id") %>%
    dplyr::transmute(
      # Primary key (grain)
      Paper_id,
      Author_Year,
      Final_Intervention,
      Final_Comparator,
      Perspective,
      Time_Horizon,
      Outcome_Measure,
      Statistic_Type,

      # Economic results & uncertainty
      Incremental_Cost,
      Incremental_Cost_Type,
      Incremental_Outcome,
      Cost_Effectiveness_Status,
      Cost_Effectiveness_Value,
      CE_CI_Lower        = CI_Lower_Value_Adjusted,
      CE_CI_Upper        = CI_Upper_Value_Adjusted,
      CE_CI_Lower_Status = CI_Lower_Status,
      CE_CI_Upper_Status = CI_Upper_Status,
      CE_Item_Nbr = if (has_item_nbr) as.character(.data$CE_Item_Nbr) else NA_character_,
      CE_Probability = if (has_ce_prob) as.numeric(.data$CE_Probability) else NA_real_,
      CE_Prob_WTP    = if (has_ce_wtp)  as.numeric(.data$CE_Prob_WTP)  else NA_real_,

      # Study & intervention metadata
      Evaluation_Method,
      Study_Design,
      Country,
      Population_Extract,
      Diagnosis,
      Setting_Category,
      Intervention_Category,
      Intervention_Subcategory,
      Quality,

      # Provenance & completeness
      Economic_Tuple_Completeness,
      Evaluation_Assembly_Mode,
      Comparison_Provenance,
      Cost_Attachment_Method,
      Final_Result_Text,
      .summary_row_id = if (has_row_id) as.integer(.data$.summary_row_id) else NA_integer_,
      .src_row_ord    = dplyr::row_number()
    ) %>%
    dplyr::arrange(
      dplyr::across(dplyr::all_of(grain_cols_chr))
    )

  if (!has_row_id) {
    out_tb <- dplyr::select(out_tb, -".summary_row_id")
  }
  if (!has_item_nbr) {
    out_tb <- dplyr::select(out_tb, -"CE_Item_Nbr")
  }
  out_tb
}

#' Classify Raw Cost-Effectiveness Result Labels
#'
#' Maps raw status strings into standardised cost-effectiveness categories.
#'
#' @param label_chr Character vector of raw cost-effectiveness result labels or status strings.
#'
#' @return Character vector of standardised classification labels.
#' @export
make_result_classification <- function(label_chr) {

  label_lower_chr <- stringr::str_to_lower(label_chr)

  dplyr::case_when(

    is.na(label_chr) ~
      NA_character_,

    stringr::str_detect(
      label_chr,
      "^[-\u2212]?\\$|^[-\u2212]?[0-9]"
    ) ~
      "Numeric",

    stringr::str_detect(
      label_lower_chr,
      "\\s+vs\\s+"
    ) ~
      "Comparison",

    stringr::str_detect(
      label_lower_chr,
      "carers? with|patient with"
    ) ~
      "Subgroup",

    stringr::str_detect(
      label_lower_chr,
      "dominant|dominated"
    ) ~
      "Status",

    stringr::str_detect(
      label_lower_chr,
      "icer|qaly|daly|cost saving"
    ) ~
      "Statistic",

    TRUE ~
      "Intervention"

  )

}

#' Make self-contained CSS, modal markup, and JS helpers for standalone HTML reports
#' @return An `htmltools::tagList` to emit once near the top of the R Markdown report.
#' @export
make_reviewer_assets_html <- function() {
  css_txt <- "
:root {
  --vr-bg: #f6f8fb;
  --vr-card: #ffffff;
  --vr-border: #dce3ec;
  --vr-text: #1c2836;
  --vr-muted: #5a6a7e;
  --vr-accent: #1d4e89;
  --vr-accent-soft: #e8f1fb;
  --vr-good-bg: #e7f6ec;
  --vr-good-fg: #146c3a;
  --vr-warn-bg: #fff4e0;
  --vr-warn-fg: #9a5b00;
  --vr-alert-bg: #fdebec;
  --vr-alert-fg: #9e1c26;
  --vr-info-bg: #eaf2fb;
  --vr-info-fg: #1d4e89;
  --vr-neutral-bg: #eef2f6;
  --vr-neutral-fg: #425265;
}
body {
  background: var(--vr-bg);
  color: var(--vr-text);
  font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif;
  font-size: 13.5px;
  line-height: 1.48;
}
.main-container {
  max-width: 98% !important;
  padding-left: 18px;
  padding-right: 18px;
}
.vr-kpi-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(175px, 1fr));
  gap: 12px;
  margin: 12px 0 16px 0;
}
.vr-kpi-card {
  background: var(--vr-card);
  border: 1px solid var(--vr-border);
  border-top: 3px solid var(--vr-accent);
  border-radius: 8px;
  padding: 12px 14px;
  box-shadow: 0 1px 2px rgba(28,40,54,0.04);
}
.vr-kpi-card.tone-good  { border-top-color: #1f8a4d; }
.vr-kpi-card.tone-warn  { border-top-color: #d48200; }
.vr-kpi-card.tone-alert { border-top-color: #c22735; }
.vr-kpi-card.tone-info  { border-top-color: #2563a6; }
.vr-kpi-card.tone-neutral { border-top-color: #7d8ca0; }
.vr-kpi-label {
  font-size: 11px;
  font-weight: 600;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--vr-muted);
  margin-bottom: 4px;
}
.vr-kpi-val {
  font-size: 24px;
  font-weight: 700;
  color: var(--vr-text);
  line-height: 1.15;
}
.vr-kpi-sub {
  font-size: 11.5px;
  color: var(--vr-muted);
  margin-top: 4px;
}
.vr-callout {
  background: var(--vr-accent-soft);
  border-left: 4px solid var(--vr-accent);
  border-radius: 6px;
  padding: 10px 14px;
  margin: 10px 0 14px 0;
  font-size: 13px;
}
.vr-callout.tone-warn {
  background: #fff8eb;
  border-left-color: #d48200;
}
.vr-filter-bar {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 6px;
  background: var(--vr-card);
  border: 1px solid var(--vr-border);
  border-radius: 7px;
  padding: 8px 10px;
  margin: 8px 0 10px 0;
}
.vr-filter-label {
  font-size: 11.5px;
  font-weight: 700;
  color: var(--vr-muted);
  margin-right: 4px;
  text-transform: uppercase;
  letter-spacing: 0.03em;
}
.vr-pill {
  appearance: none;
  border: 1px solid #c9d4e2;
  background: #f8fafd;
  color: #263648;
  border-radius: 999px;
  padding: 4px 10px;
  font-size: 12px;
  font-weight: 500;
  cursor: pointer;
  transition: background 0.14s ease, border-color 0.14s ease, color 0.14s ease;
}
.vr-pill:hover {
  background: #e9f1fb;
  border-color: #84add8;
}
.vr-pill.active {
  background: var(--vr-accent);
  border-color: var(--vr-accent);
  color: #ffffff;
}
.vr-pill-count {
  display: inline-block;
  margin-left: 4px;
  padding: 0 5px;
  border-radius: 999px;
  font-size: 10.5px;
  background: rgba(28,40,54,0.09);
}
.vr-pill.active .vr-pill-count {
  background: rgba(255,255,255,0.24);
  color: #ffffff;
}
.vr-badge {
  display: inline-block;
  padding: 2px 7px;
  border-radius: 999px;
  font-size: 11.5px;
  font-weight: 600;
  line-height: 1.3;
  white-space: nowrap;
}
.vr-badge.tone-good    { background: var(--vr-good-bg);    color: var(--vr-good-fg); }
.vr-badge.tone-warn    { background: var(--vr-warn-bg);    color: var(--vr-warn-fg); }
.vr-badge.tone-alert   { background: var(--vr-alert-bg);   color: var(--vr-alert-fg); }
.vr-badge.tone-info    { background: var(--vr-info-bg);    color: var(--vr-info-fg); }
.vr-badge.tone-neutral { background: var(--vr-neutral-bg); color: var(--vr-neutral-fg); }
.vr-more-btn {
  display: inline-block;
  margin-left: 5px;
  padding: 0 5px;
  font-size: 10.5px;
  font-weight: 600;
  color: var(--vr-accent);
  background: #edf4fc;
  border: 1px solid #c2d7ef;
  border-radius: 4px;
  cursor: pointer;
}
.vr-more-btn:hover { background: #dbe9fa; }
table.dataTable thead th.vr-has-tip {
  text-decoration: underline dotted #6e87a3;
  text-underline-offset: 3px;
  cursor: help;
}
table.dataTable thead th {
  font-size: 12px;
  background: #eef3f9;
  color: #1f3042;
  white-space: nowrap;
}
table.dataTable tbody td {
  font-size: 12.2px;
  vertical-align: top;
}
.vr-cm-wrap {
  background: var(--vr-card);
  border: 1px solid var(--vr-border);
  border-radius: 8px;
  padding: 12px 14px;
  margin: 8px 0 14px 0;
  overflow-x: auto;
}
.vr-cm-title {
  font-size: 13.5px;
  font-weight: 700;
  margin: 0 0 8px 0;
  color: var(--vr-text);
}
.vr-cm-meta {
  font-size: 12px;
  color: var(--vr-muted);
  margin: 0 0 10px 0;
}
.vr-cm-table {
  border-collapse: collapse;
  width: 100%;
  min-width: 520px;
  font-size: 12.2px;
}
.vr-cm-table th, .vr-cm-table td {
  border: 1px solid #d5dde7;
  padding: 6px 9px;
  text-align: center;
}
.vr-cm-table th {
  background: #eef3f9;
  font-weight: 600;
  color: #1f3042;
}
.vr-cm-table th.vr-cm-rowhead {
  text-align: left;
  white-space: nowrap;
}
.vr-cm-table td.vr-cm-total {
  background: #f4f7fb;
  font-weight: 700;
}
.vr-cm-pct {
  display: block;
  font-size: 10.5px;
  color: #4b5c70;
  font-weight: 400;
}
.vr-cm-hidden { display: none !important; }
#vr-float-tip {
  position: fixed;
  z-index: 9999;
  max-width: 340px;
  background: #1b2838;
  color: #f8fafc;
  font-size: 11.8px;
  line-height: 1.4;
  padding: 7px 10px;
  border-radius: 6px;
  box-shadow: 0 6px 18px rgba(15,23,42,0.28);
  pointer-events: none;
  display: none;
}
#vr-cell-modal {
  position: fixed;
  inset: 0;
  z-index: 10000;
  background: rgba(15,23,42,0.5);
  display: none;
  align-items: center;
  justify-content: center;
  padding: 20px;
}
#vr-cell-modal.open { display: flex; }
.vr-modal-box {
  background: #ffffff;
  border-radius: 10px;
  max-width: 780px;
  width: 100%;
  max-height: 82vh;
  display: flex;
  flex-direction: column;
  box-shadow: 0 18px 44px rgba(15,23,42,0.32);
  overflow: hidden;
}
.vr-modal-head {
  display: flex;
  justify-content: space-between;
  align-items: center;
  padding: 11px 16px;
  background: #eef3f9;
  border-bottom: 1px solid var(--vr-border);
  font-weight: 700;
  font-size: 13.5px;
}
.vr-modal-close {
  border: 1px solid #c2cddb;
  background: #ffffff;
  color: #263648;
  border-radius: 5px;
  padding: 2px 9px;
  font-size: 12px;
  cursor: pointer;
}
.vr-modal-body {
  padding: 14px 16px;
  overflow-y: auto;
  white-space: pre-wrap;
  word-break: break-word;
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-size: 12.2px;
  line-height: 1.5;
  color: #1c2836;
}
.dt-buttons .dt-button {
  font-size: 11.5px !important;
  padding: 3px 9px !important;
  border-radius: 4px !important;
}
.vr-empty-note {
  background: #ffffff;
  border: 1px dashed #c4d0df;
  border-radius: 8px;
  padding: 16px 18px;
  color: var(--vr-muted);
  font-size: 13px;
  margin: 10px 0;
}
"

js_txt <- "
(function() {
  window.valEscapeHtml = function(val) {
    if (val === null || val === undefined) return '';
    return String(val)
      .replace(/&/g, '&amp;')
      .replace(/</g, '&lt;')
      .replace(/>/g, '&gt;')
      .replace(/\"/g, '&quot;')
      .replace(/'/g, '&#39;');
  };

  window.valGetDtApi = function(tableId) {
    var jq = window.jQuery;
    if (!jq || !jq.fn || !jq.fn.DataTable) return null;
    var wrap = document.getElementById(tableId);
    if (!wrap) return null;
    var bodyTbl = wrap.querySelector('.dataTables_scrollBody table.dataTable');
    if (bodyTbl && jq.fn.DataTable.isDataTable(bodyTbl)) {
      return jq(bodyTbl).DataTable();
    }
    var anyDt = wrap.querySelector('table.dataTable');
    if (anyDt && jq.fn.DataTable.isDataTable(anyDt)) {
      return jq(anyDt).DataTable();
    }
    var plainTbl = wrap.querySelector('table');
    if (plainTbl && jq.fn.DataTable.isDataTable(plainTbl)) {
      return jq(plainTbl).DataTable();
    }
    return null;
  };

  window.valFindColIdx = function(api, colName) {
    if (!api || !colName) return -1;
    var target = String(colName).trim();
    var cols = api.settings()[0].aoColumns || [];
    var tmp = document.createElement('div');
    for (var i = 0; i < cols.length; i++) {
      tmp.innerHTML = cols[i].sTitle || '';
      var lbl = (tmp.textContent || tmp.innerText || '').trim();
      if (lbl === target) return i;
    }
    return -1;
  };

  window.valBadgeTone = function(val) {
    var s = String(val || '').toLowerCase();
    if (!s || s === '—' || s === 'na') return 'neutral';
    if (s.indexOf('high -') === 0 || s.indexOf('disagreement') !== -1 || s.indexOf('negative icer') !== -1 || s.indexOf('excluded:') === 0) return 'alert';
    if (s.indexOf('medium -') === 0 || s.indexOf('confirm outcome') !== -1 || s.indexOf('verify in paper') !== -1 || s.indexOf('judgement call') !== -1 || s.indexOf('sheet mismatch') !== -1) return 'warn';
    if (s === 'agreed' || s === 'ok' || s === 'kept' || s.indexOf('low -') === 0 || s.indexOf('recovered') !== -1) return 'good';
    if (s.indexOf('kept (head-to-head') === 0 || s.indexOf('realigned') !== -1 || s.indexOf('logged review') !== -1 || s.indexOf('conversion index') !== -1) return 'info';
    if (s.indexOf('dropped:') === 0 || s.indexOf('not scored') === 0 || s.indexOf('auto extraction') !== -1) return 'neutral';
    return 'neutral';
  };

  window.valBadgeRender = function(data, type) {
    var raw = (data === null || data === undefined) ? '' : String(data);
    if (type !== 'display') return raw;
    if (!raw) return '—';
    var tone = window.valBadgeTone(raw);
    return '<span class=\"vr-badge tone-' + tone + '\">' + window.valEscapeHtml(raw) + '</span>';
  };

  window.valSafeRender = function(data, type) {
    var raw = (data === null || data === undefined) ? '' : String(data);
    if (type !== 'display') return raw;
    return window.valEscapeHtml(raw);
  };

  window.valTruncateRender = function(maxChars, tableId) {
    return function(data, type, row, meta) {
      var raw = (data === null || data === undefined) ? '' : String(data);
      if (type !== 'display') return raw;
      if (!raw) return '—';
      if (raw.length <= maxChars && raw.indexOf('\\n') === -1) {
        return window.valEscapeHtml(raw);
      }
      var flat = raw.replace(/\\s+/g, ' ').trim();
      var shortTxt = flat.length > maxChars ? flat.slice(0, maxChars).trim() + '...' : flat;
      return window.valEscapeHtml(shortTxt) +
        ' <button type=\"button\" class=\"vr-more-btn\" data-vr-table=\"' + window.valEscapeHtml(tableId) +
        '\" data-vr-row=\"' + meta.row + '\" data-vr-col=\"' + meta.col + '\">Full text</button>';
    };
  };

  window.valSetActivePill = function(btn) {
    var bar = btn ? btn.closest('.vr-filter-bar') : null;
    if (!bar) return;
    var pills = bar.querySelectorAll('.vr-pill');
    for (var i = 0; i < pills.length; i++) {
      pills[i].classList.remove('active');
    }
    btn.classList.add('active');
  };

  window.valApplyTierFilter = function(btn, tableId, tierToken, tierColName) {
    window.valSetActivePill(btn);
    var api = window.valGetDtApi(tableId);
    if (!api) return;
    var colIdx = window.valFindColIdx(api, tierColName || 'Record_Tier_Key');
    if (colIdx < 0) return;
    var pat = (!tierToken || tierToken === 'T3_ALL') ? '' : tierToken;
    api.column(colIdx).search(pat, false, false).draw();
  };

  window.valApplyPillFilter = function(btn, tableId, colName, pattern, isRegex) {
    window.valSetActivePill(btn);
    var api = window.valGetDtApi(tableId);
    if (!api) return;
    var colIdx = window.valFindColIdx(api, colName);
    if (colIdx < 0) return;
    if (!pattern) {
      api.column(colIdx).search('', false, false).draw();
    } else {
      api.column(colIdx).search(pattern, !!isRegex, false).draw();
    }
  };

  window.valSwitchCmPanel = function(btn, panelId) {
    window.valSetActivePill(btn);
    var container = btn.closest('.vr-cm-switcher-block') || document;
    var scopeRoot = container.parentElement || document;
    var panels = scopeRoot.querySelectorAll('.vr-cm-panel');
    for (var i = 0; i < panels.length; i++) {
      if (panels[i].id === panelId) {
        panels[i].classList.remove('vr-cm-hidden');
      } else {
        panels[i].classList.add('vr-cm-hidden');
      }
    }
  };

  window.valBindHeaderTips = function(tableId) {
    var tipTag = document.getElementById(tableId + '_tips');
    if (!tipTag) return;
    var tips = {};
    try { tips = JSON.parse(tipTag.textContent || '{}'); } catch (e) { return; }
    var wrap = document.getElementById(tableId);
    if (!wrap) return;
    var ths = wrap.querySelectorAll('thead th');
    for (var i = 0; i < ths.length; i++) {
      var th = ths[i];
      var lbl = (th.textContent || th.innerText || '').trim();
      if (tips[lbl]) {
        th.classList.add('vr-has-tip');
        th.setAttribute('data-vr-tip', tips[lbl]);
      }
    }
  };

  window.valOpenModal = function(title, bodyText) {
    var modal = document.getElementById('vr-cell-modal');
    if (!modal) return;
    document.getElementById('vr-modal-title').textContent = title || 'Full Cell Text';
    document.getElementById('vr-modal-body').textContent = bodyText || '';
    modal.classList.add('open');
  };

  window.valCloseModal = function() {
    var modal = document.getElementById('vr-cell-modal');
    if (modal) modal.classList.remove('open');
  };

  document.addEventListener('click', function(ev) {
    var btn = ev.target.closest ? ev.target.closest('.vr-more-btn') : null;
    if (btn) {
      ev.preventDefault();
      var tableId = btn.getAttribute('data-vr-table');
      var rowIdx = parseInt(btn.getAttribute('data-vr-row'), 10);
      var colIdx = parseInt(btn.getAttribute('data-vr-col'), 10);
      var api = window.valGetDtApi(tableId);
      if (api) {
        var val = api.cell(rowIdx, colIdx).data();
        var colObj = api.settings()[0].aoColumns[colIdx];
        var tmp = document.createElement('div');
        tmp.innerHTML = colObj ? colObj.sTitle : 'Full Text';
        window.valOpenModal((tmp.textContent || 'Full Text').trim(), val === null || val === undefined ? '' : String(val));
      }
      return;
    }
    if (ev.target && ev.target.id === 'vr-cell-modal') {
      window.valCloseModal();
    }
  });

  document.addEventListener('keydown', function(ev) {
    if (ev.key === 'Escape') window.valCloseModal();
  });

  document.addEventListener('mouseover', function(ev) {
    var th = ev.target.closest ? ev.target.closest('th.vr-has-tip') : null;
    var box = document.getElementById('vr-float-tip');
    if (!th || !box) return;
    var txt = th.getAttribute('data-vr-tip');
    if (!txt) return;
    box.textContent = txt;
    box.style.display = 'block';
    var rect = th.getBoundingClientRect();
    var topPos = Math.max(8, rect.bottom + 6);
    var leftPos = Math.min(window.innerWidth - 356, Math.max(8, rect.left));
    box.style.top = topPos + 'px';
    box.style.left = leftPos + 'px';
  });

  document.addEventListener('mouseout', function(ev) {
    var th = ev.target.closest ? ev.target.closest('th.vr-has-tip') : null;
    if (!th) return;
    var box = document.getElementById('vr-float-tip');
    if (box) box.style.display = 'none';
  });

  if (window.jQuery) {
    window.jQuery(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"]', function() {
      var jq = window.jQuery;
      if (jq.fn.DataTable) {
        jq.fn.DataTable.tables({ visible: true, api: true }).columns.adjust();
      }
    });
  }
})();
"

htmltools::tagList(
  htmltools::tags[["style"]](htmltools::HTML(css_txt)),
  htmltools::tags[["div"]](id = "vr-float-tip"),
  htmltools::tags[["div"]](
    id = "vr-cell-modal",
    role = "dialog",
    `aria-modal` = "true",
    htmltools::tags[["div"]](
      class = "vr-modal-box",
      htmltools::tags[["div"]](
        class = "vr-modal-head",
        htmltools::tags[["span"]](id = "vr-modal-title", "Full Cell Text"),
        htmltools::tags[["button"]](
          type = "button",
          class = "vr-modal-close",
          onclick = "window.valCloseModal()",
          "Close"
        )
      ),
      htmltools::tags[["div"]](id = "vr-modal-body", class = "vr-modal-body")
    )
  ),
  htmltools::tags[["script"]](htmltools::HTML(js_txt))
)
}

#' Make standardised, standalone-safe reviewer DataTable with JSON tooltips, badges & modal previews
#' @param df Tibble or data frame to display.
#' @param element_id_1L_chr Unique DOM `elementId` for reliable JS/filter targeting.
#' @param tips_ls Named tooltip list from `make_header_tips_ls()`.
#' @param hide_cols_chr Columns to keep searchable for JS filtering but hidden from display.
#' @param badge_cols_chr Columns rendered as colour-coded status pills.
#' @param truncate_cols_chr Columns truncated visually with a `'Full text'` modal button (full text preserved for search/export).
#' @param max_chars_1L_int Maximum characters shown inline for truncated columns.
#' @param page_len_1L_int Default rows per page.
#' @param export_prefix_1L_chr Base filename for Copy/CSV/Excel exports.
#' @param default_tier_1L_chr Optional initial tier filter (`"interv"`, `"primary"`, `"priority"`, `"all"`).
#' @param tier_col_1L_chr Hidden tier-key column name.
#' @param empty_msg_1L_chr Plain-English message shown when `df` has 0 rows.
#' @return `htmltools::tagList` containing embedded JSON tooltips and the `DT::datatable` widget (or empty notice).
#' @export
make_reviewer_dt <- function(df,
                             element_id_1L_chr,
                             tips_ls              = NULL,
                             hide_cols_chr        = c("Record_Tier_Key", "N_Dropped_Tier0_int", "N_Dropped_Tier1_int", "N_Dropped_Tier2_int"),
                             badge_cols_chr       = c("Priority", "Index Flag", "Review Status", "Sheet Check", "Selection Action", "Change Type", "Flag Source"),
                             truncate_cols_chr    = c(
                               "Original Summary Cell", "Comparison (Intervention vs. Comparator)",
                               "Intervention", "Comparator", "Dropped / Flagged Comparator",
                               "Kept Comparison for This Intervention", "Why Flagged / Rule Basis",
                               "What We Noticed", "Suggested Action", "Extracted Result", "Plain Explanation"
                             ),
                             max_chars_1L_int     = 130L,
                             page_len_1L_int      = 25L,
                             export_prefix_1L_chr = "validation_table",
                             default_tier_1L_chr  = NULL,
                             tier_col_1L_chr      = "Record_Tier_Key",
                             empty_msg_1L_chr     = "No rows flagged in this view.") {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) {
    return(htmltools::tags[["div"]](class = "vr-empty-note", empty_msg_1L_chr))
  }

  col_names <- names(df)
  n_cols    <- length(col_names)
  all_idx0  <- seq_len(n_cols) - 1L

  hide_idx0  <- which(col_names %in% hide_cols_chr) - 1L
  badge_idx0 <- which(col_names %in% intersect(badge_cols_chr, setdiff(col_names, hide_cols_chr))) - 1L
  trunc_idx0 <- which(col_names %in% intersect(truncate_cols_chr, setdiff(col_names, c(hide_cols_chr, badge_cols_chr)))) - 1L
  plain_idx0 <- setdiff(all_idx0, c(hide_idx0, badge_idx0, trunc_idx0))

  col_defs <- list()
  if (length(hide_idx0) > 0L) {
    col_defs[[length(col_defs) + 1L]] <- list(visible = FALSE, targets = as.list(hide_idx0))
  }
  if (length(badge_idx0) > 0L) {
    col_defs[[length(col_defs) + 1L]] <- list(
      targets = as.list(badge_idx0),
      render  = DT::JS("window.valBadgeRender")
    )
  }
  if (length(trunc_idx0) > 0L) {
    col_defs[[length(col_defs) + 1L]] <- list(
      targets = as.list(trunc_idx0),
      render  = DT::JS(sprintf(
        "window.valTruncateRender(%d, %s)",
        as.integer(max_chars_1L_int),
        as.character(jsonlite::toJSON(element_id_1L_chr, auto_unbox = TRUE))
      ))
    )
  }
  if (length(plain_idx0) > 0L) {
    col_defs[[length(col_defs) + 1L]] <- list(
      targets = as.list(plain_idx0),
      render  = DT::JS("window.valSafeRender")
    )
  }

  # Embed only tooltips relevant to columns present in this table (JSON-safe, prevents </script> break)
  tip_subset <- if (!is.null(tips_ls) && is.list(tips_ls)) {
    tips_ls[intersect(col_names, names(tips_ls))]
  } else {
    list()
  }
  tip_json <- as.character(jsonlite::toJSON(tip_subset, auto_unbox = TRUE))
  tip_json <- gsub("</", "<\\/", tip_json, fixed = TRUE)

  # Optional initial tier search applied on widget init
  search_cols_opt <- NULL
  if (!is.null(default_tier_1L_chr) && tier_col_1L_chr %in% col_names) {
    tier_token <- switch(
      default_tier_1L_chr,
      interv   = "T0_INTERVENTION",
      primary  = "T1_PRIMARY",
      priority = "T2_PRIORITY",
      all      = "",
      ""
    )
    if (nzchar(tier_token)) {
      sc_ls <- vector("list", n_cols)
      t_idx <- which(col_names == tier_col_1L_chr)
      sc_ls[[t_idx]] <- list(search = tier_token)
      search_cols_opt <- sc_ls
    }
  }

  init_js <- DT::JS(sprintf(
    "function(settings, json) { window.valBindHeaderTips(%s); }",
    as.character(jsonlite::toJSON(element_id_1L_chr, auto_unbox = TRUE))
  ))

  opts_ls <- list(
    dom            = "Bfrtip",
    buttons        = list(
      list(extend = "copy",  text = "Copy",  exportOptions = list(columns = ":visible", orthogonal = "export")),
      list(extend = "csv",   text = "CSV",   filename = export_prefix_1L_chr, exportOptions = list(columns = ":visible", orthogonal = "export")),
      list(extend = "excel", text = "Excel", filename = export_prefix_1L_chr, exportOptions = list(columns = ":visible", orthogonal = "export"))
    ),
    pageLength     = as.integer(page_len_1L_int),
    lengthMenu     = list(c(15L, 25L, 50L, 100L, -1L), c("15", "25", "50", "100", "All")),
    scrollX        = TRUE,
    autoWidth      = FALSE,
    deferRender    = TRUE,
    columnDefs     = col_defs,
    initComplete   = init_js,
    orderClasses   = FALSE
  )
  if (!is.null(search_cols_opt)) {
    opts_ls[["searchCols"]] <- search_cols_opt
  }

  dt_obj <- DT::datatable(
    df,
    elementId  = element_id_1L_chr,
    rownames   = FALSE,
    escape     = FALSE,
    filter     = "top",
    extensions = "Buttons",
    class      = "display compact stripe hover",
    options    = opts_ls
  )

  htmltools::tagList(
    htmltools::tags[["script"]](
      type = "application/json",
      id   = paste0(element_id_1L_chr, "_tips"),
      htmltools::HTML(tip_json)
    ),
    dt_obj
  )
}

#' Build Interactive HTML Reviewer Guide Header
#'
#' Generates a self-contained HTML summary banner and collapsible reviewer guide explaining QA statuses and flags.
#'
#' @param visual_compare_tb Tibble of row-level pre- and post-harmonisation values and QA flags built by `make_visual_compare_tb()`.
#' @param target_currency_chr Scalar three-letter ISO currency code for harmonised outputs (default `"AUD"`).
#' @param target_price_year_int Integer scalar target price year for inflation and PPP harmonisation (default `2024L`).
#'
#' @return Character scalar containing HTML markup for the reviewer guide header.
#' @export
make_reviewer_guide_html <- function(
    visual_compare_tb,
    target_currency_chr = "AUD",
    target_price_year_int = 2024L
) {
  n_rows   <- nrow(visual_compare_tb)
  n_papers <- dplyr::n_distinct(visual_compare_tb$Paper_id)
  qa_stat  <- get_qa_status_chr(visual_compare_tb$QA_Flags)
  n_impl   <- sum(qa_stat == "Implausible")
  n_flag   <- sum(qa_stat == "Flagged")
  n_clean  <- sum(qa_stat == "Clean")
  gen_date <- format(Sys.Date(), "%d %b %Y")
  tgt_yr   <- as.character(as.integer(target_price_year_int))
  tgt_curr <- as.character(target_currency_chr)
  tgt_lbl  <- paste(tgt_yr, tgt_curr)

  css_txt <- "
    .he-qa-wrap { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Arial, sans-serif; color: #1f2937; margin-bottom: 12px; }
    .he-qa-header { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 10px; background: #0f172a; color: #f8fafc; padding: 12px 16px; border-radius: 8px 8px 0 0; }
    .he-qa-title { font-size: 16px; font-weight: 700; margin: 0; }
    .he-qa-sub { font-size: 12px; color: #cbd5e1; margin-top: 2px; }
    .he-qa-pills { display: flex; flex-wrap: wrap; gap: 6px; }
    .he-pill { font-size: 12px; font-weight: 600; padding: 3px 9px; border-radius: 999px; background: #1e293b; color: #e2e8f0; border: 1px solid #334155; }
    .he-pill-clean { background: #d1e7dd; color: #0f5132; border-color: #a3cfbb; }
    .he-pill-flag  { background: #fff3cd; color: #664d03; border-color: #ffe69c; }
    .he-pill-impl  { background: #f8d7da; color: #842029; border-color: #f1aeb5; }
    .he-guide-outer { border: 1px solid #cbd5e1; border-top: none; border-radius: 0 0 8px 8px; background: #f8fafc; }
    .he-guide-outer > summary { cursor: pointer; padding: 10px 16px; font-weight: 600; font-size: 13.5px; color: #1e3a8a; list-style: none; display: flex; align-items: center; justify-content: space-between; }
    .he-guide-outer > summary::-webkit-details-marker { display: none; }
    .he-guide-outer > summary::after { content: '+ Expand Guide'; font-size: 12px; font-weight: 600; color: #2563eb; background: #eff6ff; padding: 2px 8px; border-radius: 4px; border: 1px solid #bfdbfe; }
    .he-guide-outer[open] > summary::after { content: '- Collapse Guide'; }
    .he-guide-body { padding: 4px 16px 14px 16px; border-top: 1px solid #e2e8f0; font-size: 13px; line-height: 1.5; }
    .he-sub { border: 1px solid #e2e8f0; border-radius: 6px; background: #ffffff; margin-top: 8px; }
    .he-sub > summary { cursor: pointer; padding: 8px 12px; font-weight: 600; font-size: 13px; color: #0f172a; background: #f1f5f9; border-radius: 6px; }
    .he-sub[open] > summary { border-bottom: 1px solid #e2e8f0; border-radius: 6px 6px 0 0; }
    .he-sub-content { padding: 10px 14px; }
    .he-sub-content p { margin: 0 0 8px 0; }
    .he-sub-content ul, .he-sub-content ol { margin: 4px 0 10px 0; padding-left: 20px; }
    .he-sub-content li { margin-bottom: 5px; }
    .he-sub-content h4 { margin: 12px 0 6px 0; font-size: 13px; color: #1e3a8a; border-bottom: 1px solid #e2e8f0; padding-bottom: 3px; }
    .he-tbl { width: 100%; border-collapse: collapse; margin: 6px 0 10px 0; font-size: 12.5px; }
    .he-tbl th, .he-tbl td { border: 1px solid #e2e8f0; padding: 6px 8px; text-align: left; vertical-align: top; }
    .he-tbl th { background: #f8fafc; font-weight: 600; color: #334155; }
    .he-code { font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: 11.5px; background: #f1f5f9; padding: 1px 4px; border-radius: 3px; color: #0f172a; }
    .he-swatch { display: inline-block; padding: 1px 7px; border-radius: 4px; font-weight: 600; font-size: 11.5px; }
    .he-sw-blue  { background: #eef6ff; color: #1e3a8a; border: 1px solid #bfdbfe; }
    .he-sw-red   { background: #f8d7da; color: #842029; border: 1px solid #f1aeb5; }
    .he-sw-amber { background: #fff3cd; color: #664d03; border: 1px solid #ffe69c; }
    .he-sw-green { background: #d1e7dd; color: #0f5132; border: 1px solid #a3cfbb; }
  "

  body_html <- "
  <div class='he-qa-wrap'>
    <div class='he-qa-header'>
      <div>
        <div class='he-qa-title'>Health Economic Extraction &amp; Harmonisation &mdash; Interactive Visual QA</div>
        <div class='he-qa-sub'>Target standard: <strong>__TGT_LBL__</strong> &bull; Generated: __GEN_DATE__ &bull; 1 row = 1 economic comparison (offline standalone)</div>
      </div>
      <div class='he-qa-pills'>
        <span class='he-pill'>__N_PAPERS__ Studies</span>
        <span class='he-pill'>__N_ROWS__ Comparisons</span>
        <span class='he-pill he-pill-clean'>Clean: __N_CLEAN__</span>
        <span class='he-pill he-pill-flag'>Flagged: __N_FLAG__</span>
        <span class='he-pill he-pill-impl'>Implausible: __N_IMPL__</span>
      </div>
    </div>

    <details class='he-guide-outer'>
      <summary>Reviewer Guide, Data Dictionary &amp; Validation Workflow</summary>
      <div class='he-guide-body'>
        <p style='margin-top:8px;'>Use this interactive table to audit extracted incremental costs, outcomes, cost-effectiveness (CE) metrics, and 95% confidence/uncertainty intervals against the original raw extraction sheets. All final monetary outputs are standardised to <strong>__TGT_LBL__</strong>.</p>

        <!-- 1. CORE RULES -->
        <details class='he-sub'>
          <summary>1. Core Pipeline Rules (What Was Automated vs. Preserved)</summary>
          <div class='he-sub-content'>
            <ol>
              <li><strong>Reviewer conversions are never overwritten.</strong> Where the original Master sheet already holds a reviewer-converted __TGT_LBL__ cost or ICER (differing from the native Extended sheet value by &gt;1%), the pipeline preserves the reviewer&rsquo;s number verbatim and audits it against official macroeconomic benchmarks.</li>
              <li><strong>Unconverted &amp; foreign-currency values are harmonised via CCEMG&ndash;EPPI-Centre order.</strong> Unconverted study-year costs and backfilled CIs are inflated (or deflated, for 2025&ndash;2026 price years) in their original local currency to __TGT_YR__ first, then converted to __TGT_CURR__ using __TGT_YR__ Purchasing Power Parities (PPPs).</li>
              <li><strong>Dual-track index routing &amp; Societal decomposition:</strong>
                <ul>
                  <li><em>Healthcare &amp; Payer perspectives</em> use national <strong>Health CPI</strong> (OECD COICOP 06) and <strong>Health PPP</strong> (OECD Health PPP, falling back to World Bank General series where unavailable).</li>
                  <li><em>Societal perspectives</em> are decomposed whenever a matching Healthcare/Payer row exists for the same comparison: the healthcare component uses the <strong>Health track</strong>, and the non-healthcare residual (&Delta;C<sub>Societal</sub> &minus; &Delta;C<sub>Healthcare</sub>) uses the <strong>General track</strong> (World Bank GDP Deflator + GDP PPP). Where no matching Healthcare row exists, total societal cost uses the <strong>General track</strong>.</li>
                </ul>
              </li>
              <li><strong>Confidence interval (CI) alignment:</strong> Backfilled study-year CE CIs are scaled to match the preserved reviewer CE point estimate whenever plausible, and every scaled CI is verified to bracket its point estimate.</li>
            </ol>
          </div>
        </details>

        <!-- 2. NAVIGATION & LEGEND -->
        <details class='he-sub'>
          <summary>2. Navigating Table Controls &amp; Colour Legend</summary>
          <div class='he-sub-content'>
            <h4>Toolbar Column Presets &amp; Controls</h4>
            <ul>
              <li><strong>Cost + Raw:</strong> Comparison ID, pricing metadata, pre- vs. post-conversion costs &amp; CIs, matched snippet, <span class='he-code'>QA_Flags</span>, and raw Summary/Extended cost text.</li>
              <li><strong>Outcome + Raw:</strong> Comparison ID, incremental outcome point estimates &amp; CIs, <span class='he-code'>QA_Flags</span>, and raw outcome text.</li>
              <li><strong>CE + Raw:</strong> Comparison ID, pricing metadata, CE point estimates, status (<span class='he-code'>Dominant</span>/<span class='he-code'>Dominated</span>), pre- vs. post-scaling CE CIs, matched snippet, and raw CE/ICER text.</li>
              <li><strong>QA &amp; Audit:</strong> Compact triage view pairing <span class='he-code'>QA_Status</span>, <span class='he-code'>Reviewer_Conversion_Status</span>, <span class='he-code'>QA_Flags</span>, and original vs. final Cost and CE point estimates.</li>
              <li><strong>Select Columns / Drag Headers:</strong> Toggle any individual column, or drag column headers left/right to place any two columns side-by-side.</li>
              <li><strong>Row Filters &amp; Export:</strong> Use the filter boxes directly below headers (multi-select dropdowns for categories, sliders for numbers, substring search for text). Long text cells scroll internally. <strong>Export Filtered CSV / Excel</strong> exports only the currently filtered rows and visible columns.</li>
            </ul>
            <h4>Visual Colour Legend</h4>
            <table class='he-tbl'>
              <thead><tr><th>Highlight</th><th>Columns</th><th>Meaning</th></tr></thead>
              <tbody>
                <tr><td><span class='he-swatch he-sw-blue'>Light Blue (Bold)</span></td><td><span class='he-code'>Incremental_Cost</span>, <span class='he-code'>Cost_Effectiveness_Value</span></td><td>Final authoritative __TGT_LBL__ values used in downstream synthesis.</td></tr>
                <tr><td><span class='he-swatch he-sw-red'>Red</span></td><td><span class='he-code'>QA_Status</span> (<span class='he-code'>Implausible</span>), <span class='he-code'>Reviewer_Conversion_Status</span></td><td>High-priority discrepancy: sign flip, wrong inflation/deflation direction, or &gt;25% divergence from official benchmarks.</td></tr>
                <tr><td><span class='he-swatch he-sw-amber'>Amber</span></td><td><span class='he-code'>QA_Status</span> (<span class='he-code'>Flagged</span>), <span class='he-code'>Reviewer_Conversion_Status</span></td><td>Needs verification: ambiguous match tie, Master vs. Extended disagreement, CI bracket issue, or 10%&ndash;25% index source difference.</td></tr>
                <tr><td><span class='he-swatch he-sw-green'>Green</span></td><td><span class='he-code'>QA_Status</span> (<span class='he-code'>Clean</span>), <span class='he-code'>Reviewer_Conversion_Status</span></td><td>No automated QA flags triggered; reviewer conversion aligns within 10% of official benchmarks.</td></tr>
              </tbody>
            </table>
          </div>
        </details>

        <!-- 3. DATA DICTIONARY -->
        <details class='he-sub'>
          <summary>3. Field-by-Field Data Dictionary</summary>
          <div class='he-sub-content'>
            <h4>A. Comparison Identity &amp; Triage</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Paper_id</span>, <span class='he-code'>Author_Year</span></td><td>Unique study ID and citation label.</td><td>Copied directly from Master / Extended sheets.</td></tr>
                <tr><td><span class='he-code'>Country</span></td><td>Primary study country for macro index lookup.</td><td>Resolved from study metadata; multi-country strings match the country aligned with <span class='he-code'>Source_Currency</span>.</td></tr>
                <tr><td><span class='he-code'>Perspective</span>, <span class='he-code'>Time_Horizon</span>, <span class='he-code'>Outcome_Measure</span></td><td>Economic perspective, modelling/trial horizon, and effectiveness unit (e.g., QALY, DALY, K10).</td><td>Cleaned labels from Master/Extended sheets (<span class='he-code'>NA</span> where single/unspecified).</td></tr>
                <tr><td><span class='he-code'>QA_Status</span></td><td>Quick triage bucket (<span class='he-code'>Implausible</span>, <span class='he-code'>Flagged</span>, <span class='he-code'>Clean</span>).</td><td>Derived from <span class='he-code'>QA_Flags</span> severity.</td></tr>
                <tr><td><span class='he-code'>Final_Intervention</span> / <span class='he-code'>Final_Comparator</span></td><td>Evaluated intervention and reference comparator arms.</td><td>Standardised arm descriptions from Master extraction.</td></tr>
              </tbody>
            </table>

            <h4>B. Pricing Metadata &amp; Conversion Provenance</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Source_Currency</span></td><td>Original 3-letter ISO currency code (e.g., AUD, GBP, USD, EUR).</td><td>Priority: Summary pricing column &rarr; Extended pricing column &rarr; Extended text currency symbols &rarr; country default.</td></tr>
                <tr><td><span class='he-code'>Source_Price_Year</span></td><td>Original base/costing year of the study.</td><td>Parsed from <span class='he-code'>Year_of_Pricing</span> (Extended) or <span class='he-code'>Year of pricing &amp; Discounting</span> (Summary). Financial years (e.g., 2018&ndash;19) resolve to end year (2019). Falls back to Publication Year &minus; 1 only if unreported.</td></tr>
                <tr><td><span class='he-code'>Conversion_Index_Track</span></td><td>Macroeconomic index track applied to this row.</td><td><span class='he-code'>Health_PPP_CPI</span>, <span class='he-code'>Societal_Decomposed_Health_Plus_General</span>, <span class='he-code'>General_GDP_CPI</span>, or <span class='he-code'>Reviewer_Matched_CE_Scale</span> (<span class='he-code'>NA</span> if untouched).</td></tr>
                <tr><td><span class='he-code'>Conversion_Factor_Applied</span></td><td>Exact numeric multiplier applied to pre-conversion figures.</td><td>Official <span class='he-code'>CPI &times; PPP</span> factor, effective blended ratio for same-sign decomposed Societal rows, or verified reviewer ratio for CE CI scaling.</td></tr>
              </tbody>
            </table>

            <h4>C. Incremental Cost (Pre-Conversion vs. Final __TGT_LBL__)</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Master_Orig_Cost</span></td><td>Original incremental cost recorded in Master.</td><td>Copied verbatim prior to backfilling or harmonisation.</td></tr>
                <tr><td><span class='he-code'>Ext_Matched_Cost</span></td><td>Native study-year incremental cost from Extended sheet.</td><td>Parsed from <span class='he-code'>Matched_Cost_Ext_Text</span> in original currency &amp; year.</td></tr>
                <tr><td><span class='he-code'>Cost_Pre_Conversion</span></td><td>Cost value immediately prior to CPI/PPP scaling.</td><td>Equals <span class='he-code'>Master_Orig_Cost</span> if present, else backfilled <span class='he-code'>Ext_Matched_Cost</span>.</td></tr>
                <tr><td><strong><span class='he-code'>Incremental_Cost</span></strong></td><td><strong>Final incremental cost in __TGT_LBL__.</strong></td><td>Preserved reviewer conversion, or <span class='he-code'>Cost_Pre_Conversion</span> adjusted via the assigned index track / Societal decomposition.</td></tr>
                <tr><td><span class='he-code'>Cost_CI_Lower/Upper_Pre_Conversion</span></td><td>95% CI/UI bounds immediately prior to harmonisation.</td><td>Pre-scaling snapshot.</td></tr>
                <tr><td><strong><span class='he-code'>Cost_CI_Lower</span> / <span class='he-code'>Cost_CI_Upper</span></strong></td><td><strong>Final 95% CI/UI bounds in __TGT_LBL__.</strong></td><td>Scaled alongside <span class='he-code'>Incremental_Cost</span> (opposite-sign decomposed Societal CIs use the General index and pass bracket checks).</td></tr>
                <tr><td><span class='he-code'>Cost_Point_Source</span>, <span class='he-code'>Cost_CI_Source</span></td><td>Source provenance of final cost point and CI.</td><td><span class='he-code'>Master</span>, <span class='he-code'>Extended_Backfill</span>, <span class='he-code'>Extended_Backfill_CPI_Only</span>, or <span class='he-code'>Extended_Backfill_PPP_and_CPI</span>.</td></tr>
                <tr><td><span class='he-code'>Matched_Cost_Ext_Text</span></td><td>Exact parsed snippet from Extended matched to this row.</td><td>Automated context match on paper, arm, perspective, and horizon.</td></tr>
              </tbody>
            </table>

            <h4>D. Incremental Outcome (Unscaled)</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Incremental_Outcome</span>, <span class='he-code'>Ext_Matched_Outcome</span></td><td>Final and Extended-matched incremental effectiveness (e.g., QALYs, DALYs).</td><td>Extracted from Master or backfilled from Extended; never currency-scaled.</td></tr>
                <tr><td><span class='he-code'>Outcome_CI_Lower</span>, <span class='he-code'>Outcome_CI_Upper</span></td><td>95% CI/UI bounds for incremental outcome.</td><td>Extracted from Master or backfilled from Extended text.</td></tr>
              </tbody>
            </table>

            <h4>E. Cost-Effectiveness (ICER / ROI / BCR / NMB)</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Master_Orig_CE</span>, <strong><span class='he-code'>Cost_Effectiveness_Value</span></strong></td><td>Original Master CE value and final authoritative numeric CE value in __TGT_LBL__.</td><td>Reviewer-converted Master CE values are preserved verbatim (never overwritten).</td></tr>
                <tr><td><span class='he-code'>Cost_Effectiveness_Status</span></td><td>Qualitative quadrant outcome (<span class='he-code'>Dominant</span>, <span class='he-code'>Dominated</span>, <span class='he-code'>Similar</span>).</td><td>Parsed from Master/Summary CE text when non-numeric.</td></tr>
                <tr><td><span class='he-code'>CE_CI_Lower/Upper_Pre_Conversion</span></td><td>CE CI bounds prior to harmonisation.</td><td>Snapshot before backfilled study-year CE CIs were scaled.</td></tr>
                <tr><td><strong><span class='he-code'>CE_CI_Lower</span> / <span class='he-code'>CE_CI_Upper</span></strong></td><td><strong>Final numeric CE CI bounds.</strong></td><td>Scaled to match preserved reviewer CE scale when backfilled from unadjusted Extended text; untouched for dimensionless ROI/BCR or qualitative bounds.</td></tr>
                <tr><td><span class='he-code'>CE_CI_Source</span>, <span class='he-code'>Matched_CE_Ext_Text</span></td><td>Provenance of CE CI and exact matched Extended/Summary CE snippet.</td><td>Used to align backfilled CIs and audit reviewer conversions.</td></tr>
              </tbody>
            </table>

            <h4>F. QA &amp; Harmonisation Audit Fields + G. Raw Ground-Truth Source Text</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Harmonisation_Flag</span></td><td>Informational log of every automated scaling, preservation, or Societal decomposition action applied.</td></tr>
                <tr><td><span class='he-code'>Reviewer_Conversion_Status</span></td><td>Audit verdict comparing reviewer-implied multiplier against official Health/General benchmarks.</td></tr>
                <tr><td><span class='he-code'>QA_Flags</span></td><td>Semicolon-separated actionable warnings requiring reviewer verification.</td></tr>
                <tr><td><span class='he-code'>Raw_Sum_Pricing</span>, <span class='he-code'>Raw_Ext_Pricing</span></td><td>Verbatim pricing/discounting text from original Summary &amp; Extended sheets.</td></tr>
                <tr><td><span class='he-code'>Raw_Sum_Costs</span>, <span class='he-code'>Raw_Sum_Out</span>, <span class='he-code'>Raw_Sum_CE_2024</span></td><td>Verbatim Costs, Outcomes, and 2024 AUD CE cells from original Summary sheet.</td></tr>
                <tr><td><span class='he-code'>Raw_Ext_Results</span>, <span class='he-code'>Raw_Ext_ICER</span></td><td>Verbatim full Results and ICER/ROI/BCR text blocks from original Extended sheet.</td></tr>
              </tbody>
            </table>
          </div>
        </details>

        <!-- 4. FLAG REFERENCE -->
        <details class='he-sub'>
          <summary>4. Interpreting QA Flags &amp; Harmonisation Codes</summary>
          <div class='he-sub-content'>
            <h4>Actionable Warnings (<span class='he-code'>QA_Flags</span>)</h4>
            <table class='he-tbl'>
              <thead><tr><th>Flag</th><th>Meaning</th><th>What to Check</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>REVIEWER_CONVERSION_IMPLAUSIBLE</span></td><td>Sign flip, wrong inflation/deflation direction, or &gt;25% divergence from both Health and General official factors.</td><td>Compare <span class='he-code'>Master_Orig_CE</span> / <span class='he-code'>Master_Orig_Cost</span> against <span class='he-code'>Raw_Sum_CE_2024</span> &amp; <span class='he-code'>Raw_Ext_Results</span> for copy-paste errors, arm shifts, or unit mismatches.</td></tr>
                <tr><td><span class='he-code'>REVIEWER_CONVERSION_SOURCE_DIFF</span></td><td>Reviewer conversion differs by 10%&ndash;25% from the nearest official factor.</td><td>Usually a different published CPI/FX source, or a study-year figure accidentally left uninflated. Verify against <span class='he-code'>Raw_Sum_CE_2024</span>.</td></tr>
                <tr><td><span class='he-code'>*_MASTER_EXT_DISAGREE</span></td><td>Master and matched Extended values disagree beyond conversion/rounding tolerance.</td><td>Check for Master typos, per-patient vs. cohort unit differences, or wrong-arm automated matching.</td></tr>
                <tr><td><span class='he-code'>*_AMBIGUOUS_TIE</span></td><td>Multiple Extended snippets tied equally during matching (<span class='he-code'>AMBIGUOUS_TIE:</span> prefix).</td><td>Read <span class='he-code'>Raw_Ext_Results</span> to confirm the right comparison value was captured or fill missing <span class='he-code'>NA</span>s.</td></tr>
                <tr><td><span class='he-code'>*_POINT_OUTSIDE_CI</span> / <span class='he-code'>*_FAILED_BRACKET</span></td><td>Point estimate falls outside lower&ndash;upper CI bounds (or scaled CI failed bracket verification).</td><td>Check whether a CI from a different arm or metric (e.g., NMB vs. ICER) attached to the row.</td></tr>
              </tbody>
            </table>
            <h4>Informational Audit Codes (<span class='he-code'>Harmonisation_Flag</span> &mdash; Not Errors)</h4>
            <ul>
              <li><span class='he-code'>COST_PRESERVED_REVIEWER_CONVERSION</span> &mdash; Master cost was already converted by reviewers and kept unchanged.</li>
              <li><span class='he-code'>COST_PT_HEALTH_PPP_CPI</span> / <span class='he-code'>COST_PT_GENERAL_GDP_CPI</span> &mdash; Unconverted cost (and CI) harmonised on the Health or General track.</li>
              <li><span class='he-code'>COST_PT_SOCIETAL_DECOMPOSED_*</span> &mdash; Societal cost decomposed into Healthcare (Health track) + Non-Healthcare (General track).</li>
              <li><span class='he-code'>SOCIETAL_CI_BLENDED_FACTOR</span> / <span class='he-code'>SOCIETAL_CI_APPROX_GENERAL_INDEX</span> &mdash; Decomposed Societal CI scaled via exact blended ratio (same-sign components) or General track factor (opposite-sign components, bracket-verified).</li>
              <li><span class='he-code'>CE_CI_ALIGNED_TO_REVIEWER_SCALE</span> &mdash; Backfilled study-year CE CI scaled to match the reviewer&rsquo;s preserved __TGT_LBL__ CE point estimate.</li>
            </ul>
          </div>
        </details>

        <!-- 5. VALIDATION WORKFLOW -->
        <details class='he-sub'>
          <summary>5. Step-by-Step Reviewer Validation Workflow</summary>
          <div class='he-sub-content'>
            <ol>
              <li><strong>Triage Red (<span class='he-code'>Implausible</span>) rows first:</strong> Click <strong>QA &amp; Audit</strong> and filter <span class='he-code'>QA_Status</span> to <strong>Implausible</strong>. Switch to <strong>Cost + Raw</strong> or <strong>CE + Raw</strong> (keeping <span class='he-code'>Paper_id</span> filtered) and check the blue final value against <span class='he-code'>Raw_Sum_CE_2024</span>, <span class='he-code'>Raw_Sum_Costs</span>, and <span class='he-code'>Raw_Ext_Results</span>.</li>
              <li><strong>Work through Amber (<span class='he-code'>Flagged</span>) rows by flag family:</strong> Filter <span class='he-code'>QA_Status</span> to <strong>Flagged</strong>, then filter <span class='he-code'>QA_Flags</span> sequentially for: (a) <span class='he-code'>DISAGREE</span>, (b) <span class='he-code'>OUTSIDE_CI</span> / <span class='he-code'>FAILED_BRACKET</span>, (c) <span class='he-code'>AMBIGUOUS_TIE</span>, and (d) <span class='he-code'>SOURCE_DIFF</span>.</li>
              <li><strong>Spot-check automated harmonisations &amp; Societal splits:</strong> Clear filters, click <strong>Cost + Raw</strong>, and filter <span class='he-code'>Harmonisation_Flag</span> to <span class='he-code'>DECOMPOSED</span> or <span class='he-code'>PPP_AND_CPI</span>. Confirm <span class='he-code'>Source_Currency</span>, <span class='he-code'>Source_Price_Year</span>, and <span class='he-code'>Conversion_Factor_Applied</span> against <span class='he-code'>Raw_Ext_Pricing</span> and <span class='he-code'>Raw_Sum_Pricing</span>.</li>
              <li><strong>Verify Outcome completeness:</strong> Click <strong>Outcome + Raw</strong>, scan rows where <span class='he-code'>Incremental_Outcome</span> is blank, and check <span class='he-code'>Raw_Sum_Out</span> / <span class='he-code'>Raw_Ext_Results</span> to distinguish truly unreported outcomes from unparsed text.</li>
              <li><strong>Export decisions for reproducible updates:</strong> With your filtered subset visible, click <strong>Export Filtered Excel</strong> and add two columns&mdash;<span class='he-code'>Reviewer_Decision</span> (<span class='he-code'>Approved</span> / <span class='he-code'>Edit_Master</span> / <span class='he-code'>Override_Price_Year</span> / <span class='he-code'>Fix_Match</span>) and <span class='he-code'>Reviewer_Note</span>&mdash;so manual corrections feed cleanly back into the R pipeline.</li>
            </ol>
          </div>
        </details>
      </div>
    </details>
  </div>
  "

  tokens <- list(
    `__TGT_LBL__`  = tgt_lbl,
    `__TGT_YR__`   = tgt_yr,
    `__TGT_CURR__` = tgt_curr,
    `__GEN_DATE__` = gen_date,
    `__N_PAPERS__` = as.character(n_papers),
    `__N_ROWS__`   = as.character(n_rows),
    `__N_CLEAN__`  = as.character(n_clean),
    `__N_FLAG__`   = as.character(n_flag),
    `__N_IMPL__`   = as.character(n_impl)
  )
  for (nm in names(tokens)) {
    body_html <- gsub(nm, tokens[[nm]], body_html, fixed = TRUE)
  }

  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(css_txt)),
    htmltools::HTML(body_html)
  )
}

#' Generate standalone R Markdown source lines for a cohort validation report
#' @param report_ls Output list returned by `make_cohort_report_ls()`.
#' @return Character vector of R Markdown lines.
#' @export
make_reviewer_rmd_chr <- function(report_ls) {
  title_1L <- sprintf("%s \u2014 Input Validation Review", report_ls[["cohort_1L"]])
  sub_1L <- sprintf(
    "%d studies | %d primary intervention evaluations | %d intervention-comparator pairs | %d total extracted rows | Preferred perspective: %s",
    report_ls[["n_studies"]], report_ls[["n_interv"]], report_ls[["n_primary"]],
    report_ls[["n_all"]], report_ls[["persp_order_lbl_1L"]]
  )
  safe_yaml <- function(x) gsub('"', '\\"', as.character(x), fixed = TRUE)

  has_manuscript_1L_lgl <- is.list(report_ls[["manuscript_ls"]]) &&
    isTRUE(report_ls[["manuscript_ls"]][["has_manuscript_1L_lgl"]])

  tab9_chr <- if (has_manuscript_1L_lgl) {
    c(
      "",
      "## 9. Manuscript Summary",
      "",
      "```{r tab9_guide, echo=FALSE, message=FALSE, warning=FALSE}",
      'make_plain_english_tab_guide_html(',
      '  what_1L_chr   = "The live manuscript summary table built directly from the Summary Sheet (9A), a version comparison against the frozen draft manuscript table (9B), a study-by-study reconciliation against the Extended Sheet counts (9C), and any open notes or scope flags entered in the Summary Sheet (9D).",',
      '  how_1L_chr    = "Reads the review team\'s Summary Sheet verdicts directly (without substituting automated rule verdicts) and checks those counts against both the frozen manuscript draft and the Extended Sheet.",',
      '  action_1L_chr = "Review Section 9A for publication formatting, check any version differences in 9B, use the Action Needed By buttons in 9C to view only items requiring review-team confirmation, and clear any Open Action notes in 9D."',
      ')',
      "```",
      "",
      "```{r tab9_kpis, echo=FALSE, message=FALSE, warning=FALSE}",
      'ms_ls <- report_ls[["manuscript_ls"]]',
      'n_snap_diff <- ms_ls[["n_snapshot_diff_1L_int"]]',
      'n_intv_diff <- ms_ls[["n_interv_diff_1L_int"]]',
      'n_prim_diff <- ms_ls[["n_primary_diff_1L_int"]]',
      'n_excl_flag <- ms_ls[["n_excl_flag_1L_int"]]',
      'n_open_flag <- ms_ls[["n_open_flag_1L_int"]]',
      'val_txt_1L  <- ms_ls[["validity_summary_1L_chr"]]',
      'has_snap_lgl <- !is.null(ms_ls[["snapshot_ls"]])',
      'is_val_ok_lgl <- !is.na(val_txt_1L) && grepl(paste0("^([0-9]+) / \\\\1 TRUE", intToUtf8(36L)), val_txt_1L)',
      'make_kpi_cards_html(list(',
      '  list(label = "Summary Evaluations", value = ms_ls[["n_manuscript_eval_1L_int"]], sub = paste0(ms_ls[["n_summary_rows_1L_int"]], " study rows in Summary Sheet"), tone = "info"),',
      '  list(label = "Draft Table Diff Cells", value = if (has_snap_lgl) n_snap_diff else "\u2014", sub = if (has_snap_lgl) ms_ls[["snapshot_lbl_1L_chr"]] else "No prior draft table supplied", tone = if (!has_snap_lgl) "neutral" else if (identical(n_snap_diff, 0L)) "good" else "warn"),',
      '  list(label = "Count Diffs (1/Interv)", value = if (!is.na(n_intv_diff)) n_intv_diff else "\u2014", sub = "Summary Sheet vs. 1 per Intervention", tone = if (is.na(n_intv_diff)) "neutral" else if (identical(n_intv_diff, 0L)) "good" else "warn"),',
      '  list(label = "Count Diffs (1/Comp)", value = if (!is.na(n_prim_diff)) n_prim_diff else "\u2014", sub = "Summary Sheet vs. 1 per Comparison", tone = if (is.na(n_prim_diff)) "neutral" else if (identical(n_prim_diff, 0L)) "good" else "warn"),',
      '  list(label = "Exclusion / Scope Notes", value = n_excl_flag, sub = paste0(n_open_flag, " open double-check notes"), tone = if (n_excl_flag > 0L) "alert" else if (n_open_flag > 0L) "warn" else "good"),',
      '  list(label = "Summary Validity Check", value = if (!is.na(val_txt_1L)) val_txt_1L else "N/A", sub = if (!is.na(val_txt_1L)) "Summary Sheet check column" else "Check column not present", tone = if (is.na(val_txt_1L)) "neutral" else if (is_val_ok_lgl) "good" else "warn")',
      '))',
      "```",
      "",
      "### 9A. Interventions by Delivery Settings (Live Manuscript Table)",
      "",
      "```{r tab9a_mirror, echo=FALSE, message=FALSE, warning=FALSE}",
      'htmltools::tagList(',
      '  htmltools::tags[["div"]](class = "vr-callout", htmltools::HTML(paste0(',
      '    "<strong>How this table is built:</strong> Compiled automatically from the review team\'s Summary Sheet using the <strong>",',
      '    htmltools::htmlEscape(ms_ls[["non_clinical_lbl_1L_chr"]]),',
      '    "</strong> setting label. <strong>All settings</strong> subtotals are bolded, and zero counts are left blank for readability. ",',
      '    "All verdicts reflect the review team\'s judgements (for active disagreements with the automated spreadsheet check, see Tab 1)."' ,
      '  ))),',
      '  make_manuscript_table_html(ms_ls[["mirror_ls"]], footnotes_chr = ms_ls[["footnotes_chr"]])',
      ')',
      "```",
      "",
      "#### Downloadable Flat Table (CSV / Excel)",
      "",
      "```{r tab9a_mirror_dt, echo=FALSE, message=FALSE, warning=FALSE}",
      'mirror_flat_tb <- ms_ls[["mirror_ls"]][["numeric_tb"]]',
      'if (is.data.frame(mirror_flat_tb)) {',
      '  mirror_flat_tb <- dplyr::select(mirror_flat_tb, -dplyr::any_of("Is_Subtotal_lgl"))',
      '}',
      'make_reviewer_dt(',
      '  mirror_flat_tb,',
      '  element_id_1L_chr    = "dt_ms_mirror",',
      '  tips_ls              = report_ls[["tips_ls"]],',
      '  badge_cols_chr       = character(0),',
      '  truncate_cols_chr    = character(0),',
      '  page_len_1L_int      = 25L,',
      '  export_prefix_1L_chr = paste0(pfx, "_manuscript_mirror"),',
      '  empty_msg_1L_chr     = "No manuscript summary rows available."',
      ')',
      "```",
      "",
      "### 9B. Comparison Against Previous Draft Manuscript Table",
      "",
      "```{r tab9b_snapshot, echo=FALSE, message=FALSE, warning=FALSE}",
      'if (!is.null(ms_ls[["snapshot_ls"]])) {',
      '  snap_ls   <- ms_ls[["snapshot_ls"]]',
      '  snap_msg  <- if (identical(as.integer(snap_ls[["n_diff_cells"]]), 0L)) {',
      '    paste0("<strong>Exact match:</strong> Every sub-setting cell in the live Summary Sheet matches <strong>", htmltools::htmlEscape(ms_ls[["snapshot_lbl_1L_chr"]]), "</strong>.")',
      '  } else {',
      '    paste0("<strong>Version differences found:</strong> <strong>", snap_ls[["n_diff_cells"]], "</strong> sub-setting cell(s) differ between the live Summary Sheet and <strong>", htmltools::htmlEscape(ms_ls[["snapshot_lbl_1L_chr"]]), "</strong>. Differences are shown as <em>Previous Draft minus Live Summary Sheet</em> so the team can confirm which version is more recent.")',
      '  }',
      '  htmltools::tagList(',
      '    htmltools::tags[["div"]](class = "vr-callout", htmltools::HTML(snap_msg)),',
      '    htmltools::tags[["h4"]]("Previous Draft vs. Live Summary Sheet \u2014 Grand Totals"),',
      '    make_reviewer_dt(',
      '      snap_ls[["totals_tb"]],',
      '      element_id_1L_chr    = "dt_ms_snap_totals",',
      '      tips_ls              = report_ls[["tips_ls"]],',
      '      badge_cols_chr       = character(0),',
      '      truncate_cols_chr    = character(0),',
      '      page_len_1L_int      = 10L,',
      '      export_prefix_1L_chr = paste0(pfx, "_manuscript_snapshot_totals")',
      '    ),',
      '    htmltools::tags[["h4"]]("Sub-Setting Cells That Changed Between Versions"),',
      '    make_reviewer_dt(',
      '      snap_ls[["diff_tb"]],',
      '      element_id_1L_chr    = "dt_ms_snap_diff",',
      '      tips_ls              = report_ls[["tips_ls"]],',
      '      badge_cols_chr       = character(0),',
      '      truncate_cols_chr    = character(0),',
      '      page_len_1L_int      = 25L,',
      '      export_prefix_1L_chr = paste0(pfx, "_manuscript_snapshot_diffs"),',
      '      empty_msg_1L_chr     = "Zero differing sub-setting cells \u2014 exact cell-for-cell match with the previous draft."',
      '    )',
      '  )',
      '} else {',
      '  htmltools::tags[["div"]](class = "vr-callout", "No previous draft manuscript table was supplied for version comparison.")',
      '}',
      "```",
      "",
      "### 9C. Study-by-Study Count Check (Summary Sheet vs. Extended Sheet)",
      "",
      "```{r tab9c_callout, echo=FALSE, message=FALSE, warning=FALSE}",
      'htmltools::tags[["div"]](class = "vr-callout", htmltools::HTML(',
      '  "<strong>What this table checks:</strong> Lists only studies where the number of evaluations or verdicts tallied in the Summary Sheet differs from the automated count built from the Extended Sheet (using the review team\'s own verdicts, not automated rule verdicts). ",',
      '  "A negative difference means fewer rows were retained from the Extended Sheet; a positive difference means extra rows were extracted in the Extended Sheet. ",',
      '  "Where triage notes are available, click <strong>Review team (confirm summary count)</strong> to focus only on items needing review-team input and hide technical import notes."',
      '))',
      "```",
      "",
      "```{r tab9c_reconcile, echo=FALSE, message=FALSE, warning=FALSE}",
      'tier_lbls_chr <- c(',
      '  interv   = "One Primary Result per Intervention",',
      '  primary  = "One Primary Result per Comparison",',
      '  priority = "Priority Metric Set (ICER preferred over INMB/CBA)",',
      '  all      = "All Extracted Rows"',
      ')',
      'rec_names_chr <- names(ms_ls[["reconcile_ls"]])',
      'rec_tags_ls <- lapply(rec_names_chr, function(tr_1L) {',
      '  rec_obj_ls <- ms_ls[["reconcile_ls"]][[tr_1L]]',
      '  tag_tb     <- transform_triage_plain_english_tb(ms_ls[["reconcile_tagged_ls"]][[tr_1L]])',
      '  tr_lbl_1L  <- if (tr_1L %in% names(tier_lbls_chr)) unname(tier_lbls_chr[tr_1L]) else tr_1L',
      '  tot_tag <- if (is.data.frame(rec_obj_ls[["totals_tb"]]) && nrow(rec_obj_ls[["totals_tb"]]) > 0L) {',
      '    make_reviewer_dt(',
      '      rec_obj_ls[["totals_tb"]],',
      '      element_id_1L_chr    = paste0("dt_ms_rec_tot_", tr_1L),',
      '      tips_ls              = report_ls[["tips_ls"]],',
      '      badge_cols_chr       = character(0),',
      '      truncate_cols_chr    = character(0),',
      '      page_len_1L_int      = 10L,',
      '      export_prefix_1L_chr = paste0(pfx, "_reconcile_totals_", tr_1L)',
      '    )',
      '  } else {',
      '    NULL',
      '  }',
      '  filter_col_1L <- if (is.data.frame(tag_tb) && "Action Needed By" %in% names(tag_tb)) "Action Needed By" else "Owner"',
      '  owner_bar <- if (is.data.frame(tag_tb) && nrow(tag_tb) > 0L && filter_col_1L %in% names(tag_tb) && dplyr::n_distinct(tag_tb[[filter_col_1L]]) > 1L) {',
      '    owner_vals_chr <- sort(unique(dplyr::coalesce(as.character(tag_tb[[filter_col_1L]]), "Review team (general check)")))',
      '    owner_pills_ls <- lapply(owner_vals_chr, function(ov_1L) list(label = ov_1L, pattern = ov_1L, regex = FALSE))',
      '    make_pill_filter_bar_html(paste0("dt_ms_rec_", tr_1L), filter_col_1L, owner_pills_ls, bar_label_1L_chr = "Action needed by:", df_opt = tag_tb)',
      '  } else {',
      '    NULL',
      '  }',
      '  trunc_9c_chr <- intersect(c("Plain-English Explanation", "Triage_Bucket"), if (is.data.frame(tag_tb)) names(tag_tb) else character(0L))',
      '  diff_tag <- make_reviewer_dt(',
      '    tag_tb,',
      '    element_id_1L_chr    = paste0("dt_ms_rec_", tr_1L),',
      '    tips_ls              = report_ls[["tips_ls"]],',
      '    badge_cols_chr       = character(0),',
      '    truncate_cols_chr    = trunc_9c_chr,',
      '    page_len_1L_int      = 25L,',
      '    export_prefix_1L_chr = paste0(pfx, "_manuscript_reconcile_", tr_1L),',
      '    empty_msg_1L_chr     = "Zero differing study rows \u2014 exact match between the Summary Sheet and this evaluation set."',
      '  )',
      '  htmltools::tagList(',
      '    htmltools::tags[["h4"]](sprintf("Summary Sheet vs. %s (%d differing study row(s))", tr_lbl_1L, if (is.data.frame(tag_tb)) nrow(tag_tb) else 0L)),',
      '    tot_tag,',
      '    owner_bar,',
      '    diff_tag',
      '  )',
      '})',
      'if (length(rec_tags_ls) > 0L) {',
      '  htmltools::tagList(rec_tags_ls)',
      '} else {',
      '  htmltools::tags[["div"]](class = "vr-callout", "No evaluation sets were configured for reconciliation.")',
      '}',
      "```",
      "",
      "### 9D. Summary Sheet Notes, Scope & Validity Watchlist",
      "",
      "```{r tab9d_notes, echo=FALSE, message=FALSE, warning=FALSE}",
      'val_note_1L <- if (!is.na(ms_ls[["validity_summary_1L_chr"]])) {',
      '  paste0(" <strong>Summary validity check:</strong> ", htmltools::htmlEscape(ms_ls[["validity_summary_1L_chr"]]), ".")',
      '} else {',
      '  ""',
      '}',
      'notes_pills_ls <- list(',
      '  list(label = "Exclusion / Scope",          pattern = "Exclusion / Scope",          regex = FALSE),',
      '  list(label = "Open Action / Double-Check", pattern = "Open Action / Double-Check", regex = FALSE),',
      '  list(label = "Verdict Revision",           pattern = "Verdict Revision",           regex = FALSE),',
      '  list(label = "Closed / Checked",           pattern = "Closed / Checked",           regex = FALSE),',
      '  list(label = "Other Note",                 pattern = "Other Note",                 regex = FALSE)',
      ')',
      'htmltools::tagList(',
      '  htmltools::tags[["div"]](class = "vr-callout", htmltools::HTML(paste0(',
      '    "<strong>Automated scan of reviewer notes &amp; scope flags in the Summary Sheet:</strong> ",',
      '    nrow(ms_ls[["notes_tb"]]), " item(s) surfaced (", ms_ls[["n_excl_flag_1L_int"]],',
      '    " exclusion/scope, ", ms_ls[["n_open_flag_1L_int"]], " open double-check).", val_note_1L',
      '  ))),',
      '  make_pill_filter_bar_html("dt_ms_notes", "Status", notes_pills_ls, bar_label_1L_chr = "Status:", df_opt = ms_ls[["notes_tb"]]),',
      '  make_reviewer_dt(',
      '    ms_ls[["notes_tb"]],',
      '    element_id_1L_chr    = "dt_ms_notes",',
      '    tips_ls              = report_ls[["tips_ls"]],',
      '    badge_cols_chr       = character(0),',
      '    truncate_cols_chr    = c("Text"),',
      '    page_len_1L_int      = 25L,',
      '    export_prefix_1L_chr = paste0(pfx, "_manuscript_summary_notes"),',
      '    empty_msg_1L_chr     = "No open notes, scope/exclusion flags, or failed validity checks were found in the Summary Sheet."',
      '  )',
      ')',
      "```",
      ""
    )
  } else {
    character(0L)
  }

  c(
    "---",
    sprintf('title: "%s"', safe_yaml(title_1L)),
    sprintf('subtitle: "%s"', safe_yaml(sub_1L)),
    sprintf('date: "Generated %s"', format(Sys.Date(), "%Y-%m-%d")),
    "output:",
    "  html_document:",
    "    self_contained: true",
    "    theme: flatly",
    "    toc: false",
    "---",
    "",
    "```{r setup_assets, echo=FALSE, message=FALSE, warning=FALSE}",
    "knitr::opts_chunk[['set']](echo = FALSE, message = FALSE, warning = FALSE)",
    'def_t <- report_ls[["default_tier_1L"]]',
    'pfx   <- tolower(report_ls[["cohort_tag_1L"]])',
    'ad_def_ls <- make_active_disagreement_ls(report_ls, tier_1L_chr = def_t)',
    "make_reviewer_assets_html()",
    "```",
    "",
    "# {.tabset .tabset-fade}",
    "",
    "## 1. Overview",
    "",
    "```{r overview_guide_card, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = "A high-level summary of all included studies, how duplicate analyses within studies were narrowed to one primary result per intervention, and where the automated spreadsheet check actively disagreed with the review team\'s judgements.",',
    '  how_1L_chr    = "Every extracted row was linked to the Summary Sheet and cross-checked using standard cost-effectiveness threshold rules (Tab 4). Because the automated check only reads numbers entered in the spreadsheet and cannot inspect full-text papers, rows where the automated check deferred to Uncertain due to missing confidence intervals or probabilities are treated as expected information gaps rather than disagreements.",',
    '  action_1L_chr = "Review the Definite Contradictions table below and any High-Priority Data Flags on Tab 2 first. Optional checks (where spreadsheet numbers met a rule while reviewers recorded Uncertain) only need attention if you wish to double-check full-text caveats."',
    ')',
    "```",
    "",
    "```{r overview_kpis, echo=FALSE, message=FALSE, warning=FALSE}",
    'n_high_iss  <- sum(report_ls[["issues_tb"]][["Priority"]] == "High - Check Source", na.rm = TRUE)',
    'n_tot_ad    <- ad_def_ls[["n_total_1L_int"]]',
    'n_agr_ad    <- ad_def_ls[["n_agreed_1L_int"]]',
    'n_gap_ad    <- ad_def_ls[["n_info_gap_1L_int"]]',
    'n_def_ad    <- ad_def_ls[["n_definite_diff_1L_int"]]',
    'n_high_ad   <- ad_def_ls[["n_high_diff_1L_int"]]',
    'n_opt_ad    <- ad_def_ls[["n_optional_diff_1L_int"]]',
    'pct_no_conf <- if (n_tot_ad > 0L) paste0(round(100 * (n_agr_ad + n_gap_ad) / n_tot_ad, 1L), "%") else "\u2014"',
    'make_kpi_cards_html(list(',
    '  list(label = "Studies Included", value = report_ls[["n_studies"]], sub = paste0(report_ls[["n_all"]], " total extracted rows"), tone = "info"),',
    '  list(label = "Primary Evaluations", value = report_ls[["n_interv"]], sub = paste0("1 per intervention (", report_ls[["n_primary"]], " for 1 per comparison)"), tone = "info"),',
    '  list(label = "No Conflict with Rules", value = pct_no_conf, sub = paste0(n_agr_ad, " exact matches + ", n_gap_ad, " expected info gaps"), tone = "good"),',
    '  list(label = "Definite Contradictions", value = n_def_ad, sub = paste0(n_high_ad, " opposite verdict(s), ", n_def_ad - n_high_ad, " boundary shift(s)"), tone = if (n_high_ad > 0L) "alert" else if (n_def_ad > 0L) "warn" else "good"),',
    '  list(label = "Optional Checks", value = n_opt_ad, sub = "Rules definite, review team Uncertain", tone = if (n_opt_ad > 0L) "neutral" else "good"),',
    '  list(label = "Tab 2 High-Priority Flags", value = n_high_iss, sub = paste0(nrow(report_ls[["issues_tb"]]), " total logged or automated data flags"), tone = if (n_high_iss > 0L) "alert" else "good")',
    '))',
    "```",
    "",
    "```{r overview_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'htmltools::tags[["div"]](class = "vr-callout", htmltools::HTML(paste0(',
    '  "<strong>How a single primary result is chosen when a study reports multiple analyses:</strong> ",',
    '  "Longest follow-up / time horizon is chosen first, followed by perspective order (<strong>",',
    '  htmltools::htmlEscape(report_ls[["persp_order_lbl_1L"]]), "</strong>), and study type priority ",',
    '  "(Cost-Utility [CUA] &gt; Cost-Benefit [CBA] &gt; Return on Investment [ROI] &gt; Cost-Effectiveness [CEA]). ",',
    '  if (isTRUE(report_ls[["has_excl_fn_lgl"]])) {',
    '    paste0("Out-of-scope arms (<strong>", htmltools::htmlEscape(report_ls[["exclude_lbl_1L"]]), "</strong>) are excluded from the primary summary counts but remain visible for audit on Tabs 2, 5B, and 8.")',
    '  } else {',
    '    "No out-of-scope intervention exclusion filter was applied in this run."',
    '  }',
    ')))',
    "```",
    "",
    "### Active Disagreements Only (Excluding Expected Information Gaps)",
    "",
    "```{r overview_active_diff_callout, echo=FALSE, message=FALSE, warning=FALSE}",
    'htmltools::tags[["div"]](class = "vr-callout", htmltools::HTML(paste0(',
    '  "<strong>Why ", ad_def_ls[["n_info_gap_1L_int"]], " rows are excluded from the action list below:</strong> ",',
    '  "In those evaluations, the review team reached a definite verdict using the full-text paper (e.g., CEAC curves or narrative sensitivity analyses), while the automated check defaulted to <em>Uncertain</em> because confidence intervals or probabilities were not entered in the spreadsheet. ",',
    '  "Those are expected information gaps rather than errors; the tables below focus strictly on the <strong>",',
    '  ad_def_ls[["n_definite_diff_1L_int"]], " definite contradiction(s)</strong> (plus <strong>",',
    '  ad_def_ls[["n_optional_diff_1L_int"]], " optional check(s)</strong> where spreadsheet figures met a definite rule while the review team recorded Uncertain)."' ,
    ')))',
    "```",
    "",
    "#### Breakdown of Primary Evaluations",
    "",
    "```{r overview_ad_summary_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  ad_def_ls[["summary_counts_tb"]],',
    '  element_id_1L_chr    = "dt_ad_summary",',
    '  tips_ls              = NULL,',
    '  badge_cols_chr       = character(0),',
    '  truncate_cols_chr    = character(0),',
    '  page_len_1L_int      = 10L,',
    '  export_prefix_1L_chr = paste0(pfx, "_active_disagreement_summary")',
    ')',
    "```",
    "",
    "#### Active Disagreements by Manuscript Intervention Category",
    "",
    "```{r overview_ad_by_cat_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  ad_def_ls[["by_category_tb"]],',
    '  element_id_1L_chr    = "dt_ad_by_cat",',
    '  tips_ls              = NULL,',
    '  badge_cols_chr       = character(0),',
    '  truncate_cols_chr    = character(0),',
    '  page_len_1L_int      = 20L,',
    '  export_prefix_1L_chr = paste0(pfx, "_active_disagreements_by_category"),',
    '  empty_msg_1L_chr     = "Zero active disagreements across all intervention categories."',
    ')',
    "```",
    "",
    "#### Priority Action List: Definite Contradictions (Opposite Verdicts & Boundary Shifts)",
    "",
    "```{r overview_ad_definite_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  ad_def_ls[["definite_diff_tb"]],',
    '  element_id_1L_chr    = "dt_ad_definite",',
    '  tips_ls              = report_ls[["tips_ls"]],',
    '  badge_cols_chr       = character(0),',
    '  truncate_cols_chr    = c("Intervention Detail", "Comparator", "Extracted Result", "Suggested Check"),',
    '  page_len_1L_int      = 15L,',
    '  export_prefix_1L_chr = paste0(pfx, "_definite_contradictions"),',
    '  empty_msg_1L_chr     = "Zero definite contradictions between the review team and automated rules in this cohort."',
    ')',
    "```",
    "",
    "#### Optional Check: Automated Rule Definite, Review Team Marked Uncertain",
    "",
    "```{r overview_ad_optional_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  ad_def_ls[["optional_diff_tb"]],',
    '  element_id_1L_chr    = "dt_ad_optional",',
    '  tips_ls              = report_ls[["tips_ls"]],',
    '  badge_cols_chr       = character(0),',
    '  truncate_cols_chr    = c("Intervention Detail", "Comparator", "Extracted Result", "Suggested Check"),',
    '  page_len_1L_int      = 10L,',
    '  export_prefix_1L_chr = paste0(pfx, "_optional_rules_definite_rev_uncertain"),',
    '  empty_msg_1L_chr     = "No evaluations where the automated rule was definite while the review team marked Uncertain."',
    ')',
    "```",
    "",
    "### Evaluation Set Coverage Summary",
    "",
    "```{r overview_scope_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  report_ls[["scope_tb"]],',
    '  element_id_1L_chr    = "dt_scope",',
    '  tips_ls              = report_ls[["tips_ls"]],',
    '  badge_cols_chr       = character(0),',
    '  truncate_cols_chr    = character(0),',
    '  page_len_1L_int      = 15L,',
    '  export_prefix_1L_chr = paste0(pfx, "_scope_summary")',
    ')',
    "```",
    "",
    "### Full Verdict Comparison Matrix (All Categories Including Expected Info Gaps)",
    "",
    "```{r cm_note, echo=FALSE, message=FALSE, warning=FALSE}",
    'htmltools::tags[["div"]](class = "vr-callout", htmltools::HTML(',
    '  "<strong>Reading this grid:</strong> Rows show the <strong>Review Team Verdict</strong>; columns show the <strong>Automated Rule Verdict</strong>. ",',
    '  "Large numbers in the rightmost <em>Uncertain</em> column are expected where uncertainty figures were not entered in the spreadsheet\u2014use the <em>Active Disagreements Only</em> tables above for reviewer follow-up."',
    '))',
    "```",
    "",
    "```{r cm_switcher, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_cm_switcher_html(report_ls[["cm_panels_meta"]])',
    "```",
    "",
    "```{r cm_panels, echo=FALSE, message=FALSE, warning=FALSE}",
    "htmltools::tagList(",
    '  make_confusion_heatmap_html(report_ls[["cm_interv_ls"]],   report_ls[["cm_interv_heading_1L"]],   panel_id_1L_chr = "cm_interv",   hidden_1L_lgl = !identical(def_t, "interv")),',
    '  make_confusion_heatmap_html(report_ls[["cm_primary_ls"]],  report_ls[["cm_primary_heading_1L"]],  panel_id_1L_chr = "cm_primary",  hidden_1L_lgl = !identical(def_t, "primary")),',
    '  make_confusion_heatmap_html(report_ls[["cm_priority_ls"]], report_ls[["cm_priority_heading_1L"]], panel_id_1L_chr = "cm_priority", hidden_1L_lgl = !identical(def_t, "priority")),',
    '  make_confusion_heatmap_html(report_ls[["cm_all_ls"]],      report_ls[["cm_all_heading_1L"]],      panel_id_1L_chr = "cm_all",      hidden_1L_lgl = !identical(def_t, "all"))',
    ")",
    "```",
    "",
    "## 2. Data Input Issues",
    "",
    "```{r tab2_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = "A combined action list of potential spreadsheet errors, citation or value mismatches, currency conversion warnings, and study notes logged by the team.",',
    '  how_1L_chr    = "Automatically merges project notes with cross-checks comparing the Summary Sheet, Extended Sheet, and currency conversion index.",',
    '  action_1L_chr = "Click High - Check Source first to review priority items against the original papers. Items marked Low - Info or queued for upstream data cleanup are shown for transparency only."',
    ')',
    "```",
    "",
    "```{r tab2_filters, echo=FALSE, message=FALSE, warning=FALSE}",
    "htmltools::tagList(",
    '  make_pill_filter_bar_html("dt_issues", "Priority", list(',
    '    list(label = "High - Check Source", pattern = "High - Check Source", regex = FALSE),',
    '    list(label = "Medium - Review",     pattern = "Medium - Review",     regex = FALSE),',
    '    list(label = "Low - Info",          pattern = "Low - Info",          regex = FALSE)',
    '  ), bar_label_1L_chr = "Priority:", df_opt = report_ls[["issues_tb"]]),',
    '  make_pill_filter_bar_html("dt_issues", "Flag Source", list(',
    '    list(label = "Logged Review Note",    pattern = "Logged Review Note",    regex = FALSE),',
    '    list(label = "Sheet Mismatch",        pattern = "Sheet Mismatch",        regex = FALSE),',
    '    list(label = "Conversion Index",      pattern = "Conversion Index",      regex = FALSE),',
    '    list(label = "Auto Extraction Check", pattern = "Auto Extraction Check", regex = FALSE)',
    '  ), bar_label_1L_chr = "Flag source:", df_opt = report_ls[["issues_tb"]])',
    ")",
    "```",
    "",
    "```{r tab2_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  report_ls[["issues_tb"]],',
    '  element_id_1L_chr    = "dt_issues",',
    '  tips_ls              = report_ls[["tips_ls"]],',
    '  export_prefix_1L_chr = paste0(pfx, "_data_input_issues"),',
    '  empty_msg_1L_chr     = "No data input issues or manual review notes flagged for this cohort."',
    ')',
    "```",
    "",
    "## 3. Sheet & Currency Checks",
    "",
    "```{r tab3_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = paste0("Two quality checks: (1) rows where figures or text in the Summary Sheet differ from the Extended Sheet, and (2) the currency, inflation (CPI), and exchange-rate (PPP) factors used to convert reported costs into ", report_ls[["target_lbl_1L"]], "."),',
    '  how_1L_chr    = "Cross-checks linked rows between the two workbooks and audits each paper\'s original currency and cost year against published CPI/PPP conversion tables.",',
    '  action_1L_chr = "Inspect any rows listed in the top table, then filter the Currency Audit table to High - Check Source or Medium - Review to confirm unusual currencies or base years."',
    ')',
    "```",
    "",
    "### Summary vs. Extended Sheet Mismatches",
    "",
    "```{r tab3_sheet_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  report_ls[["conv_ls"]][["row_tb"]],',
    '  element_id_1L_chr    = "dt_sheet",',
    '  tips_ls              = report_ls[["tips_ls"]],',
    '  truncate_cols_chr    = c("Summary Sheet", "Audit Note", paste0("Extended Cost (", report_ls[["target_lbl_1L"]], ")")),',
    '  page_len_1L_int      = 15L,',
    '  export_prefix_1L_chr = paste0(pfx, "_sheet_mismatches"),',
    '  empty_msg_1L_chr     = "Zero Summary vs. Extended sheet mismatches flagged."',
    ')',
    "```",
    "",
    "### Paper-Level Currency / CPI / PPP Conversion Audit",
    "",
    "```{r tab3_index_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    "htmltools::tagList(",
    '  make_pill_filter_bar_html("dt_index", "Index Flag", list(',
    '    list(label = "High - Check Source", pattern = "High - Check Source", regex = FALSE),',
    '    list(label = "Medium - Review",     pattern = "Medium - Review",     regex = FALSE),',
    '    list(label = "OK",                  pattern = paste0("^OK", intToUtf8(36L)), regex = TRUE)',
    '  ), bar_label_1L_chr = "Index flag:", df_opt = report_ls[["conv_ls"]][["idx_tb"]]),',
    '  make_reviewer_dt(',
    '    report_ls[["conv_ls"]][["idx_tb"]],',
    '    element_id_1L_chr    = "dt_index",',
    '    tips_ls              = report_ls[["tips_ls"]],',
    '    truncate_cols_chr    = c("Flag Detail", "Notes"),',
    '    page_len_1L_int      = 25L,',
    '    export_prefix_1L_chr = paste0(pfx, "_currency_index"),',
    '    empty_msg_1L_chr     = "No currency/conversion audit table supplied for this cohort."',
    '  )',
    ")",
    "```",
    "",
    "## 4. CE Assessment Check",
    "",
    "```{r tab4_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = "A row-by-row comparison of the review team\'s cost-effectiveness verdict against an automated check applied strictly to the numbers entered in the spreadsheet.",',
    '  how_1L_chr    = "Applies the willingness-to-pay thresholds and probability cut-off shown below to each study\'s converted ICER, net benefit, or ROI. The automated check cannot read full-text papers, so it serves as a second pair of eyes rather than an override.",',
    '  action_1L_chr = "Click Disagreements, Negative ICER sign, or Confirm outcome unit to focus on rows needing review. Rows marked Verify (no CI) usually reflect uncertainty reported only in the full-text paper."',
    ')',
    "```",
    "",
    "```{r tab4_callout, echo=FALSE, message=FALSE, warning=FALSE}",
    'low_s  <- paste0(report_ls[["currency_sym_1L"]], transform_fmt_amt_chr(report_ls[["t_low_1L"]]))',
    'high_s <- paste0(report_ls[["currency_sym_1L"]], transform_fmt_amt_chr(report_ls[["t_high_1L"]]))',
    'prob_s <- paste0(round(100 * report_ls[["prob_cut_1L"]]), "%")',
    'gt_txt <- if (isTRUE(report_ls[["gt_high_not_ce_1L_lgl"]])) {',
    '  paste0("Estimates above ", high_s, " are scored <strong>Not cost-effective</strong> regardless of whether confidence intervals or probabilities were entered (upper-threshold rule).")',
    '} else {',
    '  paste0("Estimates above ", high_s, " are evaluated against ", high_s, " using available confidence interval or probability evidence.")',
    '}',
    'htmltools::tags[["div"]](class = "vr-callout", htmltools::HTML(paste0(',
    '  "<strong>Automated scoring thresholds:</strong> Lower willingness-to-pay = <strong>", htmltools::htmlEscape(low_s),',
    '  "</strong> | Upper willingness-to-pay = <strong>", htmltools::htmlEscape(high_s),',
    '  "</strong> | Minimum probability of cost-effectiveness = <strong>", htmltools::htmlEscape(prob_s), "</strong>. ", gt_txt',
    ')))',
    "```",
    "",
    "```{r tab4_filters, echo=FALSE, message=FALSE, warning=FALSE}",
    "htmltools::tagList(",
    '  make_tier_filter_bar_html("dt_ce", report_ls[["tier_counts_ls"]], default_tier_1L_chr = def_t),',
    '  make_pill_filter_bar_html("dt_ce", "Review Status", list(',
    '    list(label = "Disagreements",        pattern = "Action: Check disagreement",           regex = FALSE),',
    '    list(label = "Negative ICER sign",   pattern = "Action: Check negative ICER sign",     regex = FALSE),',
    '    list(label = "Confirm outcome unit", pattern = "Action: Confirm outcome unit",         regex = FALSE),',
    '    list(label = "Verify (no CI)",       pattern = "Verify in paper (no CI extracted)",    regex = FALSE),',
    '    list(label = "ROI > 1 judgement",    pattern = "ROI > 1 (judgement call)",             regex = FALSE),',
    '    list(label = "Natural unit",         pattern = "Natural-unit result (judgement call)", regex = FALSE),',
    '    list(label = "Not scored",           pattern = "Not scored (missing / not reported)",  regex = FALSE),',
    '    list(label = "Agreed",               pattern = "Agreed",                               regex = FALSE)',
    '  ), bar_label_1L_chr = "Review status:", df_opt = report_ls[["ce_tb"]])',
    ")",
    "```",
    "",
    "```{r tab4_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  report_ls[["ce_tb"]],',
    '  element_id_1L_chr    = "dt_ce",',
    '  tips_ls              = report_ls[["tips_ls"]],',
    '  default_tier_1L_chr  = def_t,',
    '  export_prefix_1L_chr = paste0(pfx, "_ce_assessment")',
    ')',
    "```",
    "",
    "## 5A. Overlapping Metrics",
    "",
    "```{r tab5a_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = "Secondary economic metrics (such as Net Monetary Benefit, Cost-Benefit Ratio, or Return on Investment) that were set aside so the same study comparison is not counted twice.",',
    '  how_1L_chr    = "Whenever a study reported both an ICER (cost per QALY/DALY) and another economic metric for the exact same comparison, time horizon, perspective, and outcome, the ICER was kept as the primary metric and the duplicate metric was logged here.",',
    '  action_1L_chr = "Audit trail only \u2014 check only if you believe a non-ICER metric should have been preferred for a specific study."',
    ')',
    "```",
    "",
    "```{r tab5a_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  report_ls[["overlap_tb"]],',
    '  element_id_1L_chr    = "dt_overlap",',
    '  tips_ls              = report_ls[["tips_ls"]],',
    '  truncate_cols_chr    = c("Comparison (Intervention vs. Comparator)", "Dropped Result", "Kept Primary Metric in Same Cell"),',
    '  export_prefix_1L_chr = paste0(pfx, "_overlapping_metrics"),',
    '  empty_msg_1L_chr     = "No overlapping INMB/CBA/ROI rows were dropped."',
    ')',
    "```",
    "",
    "## 5B. Dropped & Excluded",
    "",
    "```{r tab5b_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = "All secondary comparator arms and out-of-scope interventions that were excluded from the one-result-per-intervention summary count.",',
    '  how_1L_chr    = "When a study tested one intervention against multiple comparators (e.g., both Usual Care and another active treatment), standard care/waitlist was prioritised to avoid double-counting, and extra comparators were logged here.",',
    '  action_1L_chr = "Audit trail only \u2014 use the filter buttons below if you want to verify why a specific comparison or out-of-scope arm was left out of the primary summary."',
    ')',
    "```",
    "",
    "```{r tab5b_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'drop_pills <- list(',
    '  list(label = "Excluded: import artifacts",              pattern = "^Excluded: (umbrella|malformed|control / reference)", regex = TRUE),',
    '  list(label = "Kept (H2H only)",                         pattern = "Kept (head-to-head comparator only)", regex = FALSE),',
    '  list(label = "Dropped: active H2H",                     pattern = "Dropped: active head-to-head comparator", regex = FALSE),',
    '  list(label = "Dropped: secondary to TAU",               pattern = "Dropped: secondary to TAU / Standard care", regex = FALSE),',
    '  list(label = "Dropped: Waitlist / Combo / Psych / Other", pattern = "^Dropped: (secondary to Waitlist|more complex|psychotherapy|secondary comparator)", regex = TRUE)',
    ')',
    'if (isTRUE(report_ls[["has_excl_fn_lgl"]])) {',
    '  drop_pills <- c(list(list(label = "Excluded (out of scope)", pattern = report_ls[["exclude_reason_1L"]], regex = FALSE)), drop_pills)',
    '}',
    "htmltools::tagList(",
    '  make_pill_filter_bar_html("dt_drop5b", "Selection Action", drop_pills, bar_label_1L_chr = "Selection action:", df_opt = report_ls[["interv_dropped_tb"]]),',
    '  make_reviewer_dt(',
    '    report_ls[["interv_dropped_tb"]],',
    '    element_id_1L_chr    = "dt_drop5b",',
    '    tips_ls              = report_ls[["tips_ls"]],',
    '    export_prefix_1L_chr = paste0(pfx, "_dropped_and_excluded"),',
    '    empty_msg_1L_chr     = "No secondary comparator drops or out-of-scope exclusions in this cohort."',
    '  )',
    ")",
    "```",
    "",
    "## 6. Change History",
    "",
    "```{r tab6_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = "A log of records or verdicts that changed between the previous locked data snapshot and this report.",',
    '  how_1L_chr    = "Compares each study row in the current dataset against the prior baseline snapshot.",',
    '  action_1L_chr = "Use this tab to confirm that recent spreadsheet corrections flowed through as expected."',
    ')',
    "```",
    "",
    "```{r tab6_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  report_ls[["changes_tb"]],',
    '  element_id_1L_chr    = "dt_changes",',
    '  tips_ls              = report_ls[["tips_ls"]],',
    '  export_prefix_1L_chr = paste0(pfx, "_change_history"),',
    '  empty_msg_1L_chr     = "No prior baseline snapshot supplied (or zero changes detected between versions)."',
    ')',
    "```",
    "",
    "## 7. Column Glossary",
    "",
    "```{r tab7_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = "A plain-English dictionary defining every column header, evaluation tier, and status badge used across the report.",',
    '  how_1L_chr    = "Maintained alongside the report generator so definitions stay aligned with the tables.",',
    '  action_1L_chr = "Use the search box to look up any unfamiliar label or column heading."',
    ')',
    "```",
    "",
    "```{r tab7_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_reviewer_dt(',
    '  report_ls[["glossary_tb"]],',
    '  element_id_1L_chr    = "dt_glossary",',
    '  tips_ls              = NULL,',
    '  badge_cols_chr       = character(0),',
    '  truncate_cols_chr    = character(0),',
    '  page_len_1L_int      = 50L,',
    '  export_prefix_1L_chr = paste0(pfx, "_glossary")',
    ')',
    "```",
    "",
    "## 8. Full Reference Dataset",
    "",
    "```{r tab8_guide, echo=FALSE, message=FALSE, warning=FALSE}",
    'make_plain_english_tab_guide_html(',
    '  what_1L_chr   = "The complete searchable table of every extracted economic evaluation across all perspectives, time horizons, and comparators.",',
    '  how_1L_chr    = "Combines the cleaned Extended Sheet with linked Summary Sheet verdicts, automated check results, and selection flags.",',
    '  action_1L_chr = "Use the evaluation-set buttons at the top to switch between primary results and all extracted rows, or click CSV / Excel to export a filtered view."',
    ')',
    "```",
    "",
    "```{r tab8_dt, echo=FALSE, message=FALSE, warning=FALSE}",
    "htmltools::tagList(",
    '  make_tier_filter_bar_html("dt_full", report_ls[["tier_counts_ls"]], default_tier_1L_chr = def_t),',
    '  make_reviewer_dt(',
    '    report_ls[["full_tb"]],',
    '    element_id_1L_chr    = "dt_full",',
    '    tips_ls              = report_ls[["tips_ls"]],',
    '    default_tier_1L_chr  = def_t,',
    '    export_prefix_1L_chr = paste0(pfx, "_full_dataset")',
    '  )',
    ")",
    "```",
    tab9_chr,
    ""
  )
}


#' Build Row-Level Footnote Marker Strings
#'
#' Assigns formatted footnote markers to rows within a report sub-table.
#'
#' @param sub_tb Tibble subset corresponding to a single report table block.
#'
#' @return Character vector of footnote marker labels for `sub_tb`.
#' @export
make_row_footnote_labels_chr <- function(sub_tb) {
  desc_chr     <- stringr::str_squish(as.character(sub_tb[["Specific_Interventions"]]))
  has_desc_lgl <- !is.na(desc_chr) & nzchar(desc_chr) &
    !desc_chr %in% c("\u2014", "-", "NA", "No detailed intervention description recorded.")
  labels_chr   <- rep(NA_character_, nrow(sub_tb))
  if (any(has_desc_lgl)) {
    labels_chr[has_desc_lgl] <- make_alpha_footnote_labels_chr(sum(has_desc_lgl))
  }
  labels_chr
}

#' Apply Unit Scale Multipliers to Numeric Values
#'
#' Multiplies numeric values by their corresponding scale factors (e.g., million, billion).
#'
#' @param values_dbl Numeric vector of unscaled point or interval values.
#' @param scales_chr Character vector of unit scale labels corresponding to `values_dbl`.
#' @param scale_multipliers_dbl Named numeric vector mapping unit scale strings (e.g., `"million"`, `"billion"`) to multipliers.
#'
#' @return Numeric vector of scaled values.
#' @export
make_scaled_numeric_values <- function(
    values_dbl,
    scales_chr,
    scale_multipliers_dbl
) {
  multipliers_dbl <- unname(
    scale_multipliers_dbl[scales_chr]
  )
  multipliers_dbl[is.na(multipliers_dbl)] <- 1
  values_dbl * multipliers_dbl
}

#' Apply Section A Dominant and Dominated Classification Rules
#'
#' Classifies evaluations with explicit dominant or dominated status or unambiguous quadrant dominance.
#'
#' @param work_tb Tibble of harmonised cost-effectiveness rows prepared for sequential rule classification.
#' @param t_low_aud_1L_dbl Numeric scalar lower willingness-to-pay threshold in AUD (e.g., 28,000 AUD/QALY).
#' @param t_high_aud_1L_dbl Numeric scalar upper willingness-to-pay threshold in AUD (e.g., 50,000 AUD/QALY).
#' @param prob_cut_1L_dbl Numeric scalar probability threshold used to classify probabilistic cost-effectiveness.
#' @param intl_gt_high_not_ce_1L_lgl Logical - classify all international
#'   results as not cost-effective when point estimate exceeds
#'   `t_high_aud_1L_dbl` (regardless of uncertainty bounds).
#'
#' @return Character vector of Section A classifications (`NA` where deferred to later sections).
#' @export
make_sec_a_ce_chr <- function(
    work_tb,
    t_low_aud_1L_dbl  = 64000,
    t_high_aud_1L_dbl = 96000,
    prob_cut_1L_dbl   = 0.60,
    intl_gt_high_not_ce_1L_lgl = TRUE
) {
  wtp_ref_dbl  <- dplyr::coalesce(work_tb[[".study_wtp_aud_dbl"]], work_tb[[".ce_val_dbl"]])
  prob_wtp_dbl <- get_vec_typed(work_tb, ".prob_wtp_dbl", "numeric")
  is_intl_lgl  <- dplyr::coalesce(work_tb[[".is_intl_lgl"]], FALSE)
  is_sw_lgl    <- dplyr::coalesce(work_tb[[".sw_quad_lgl"]], FALSE)
  sw_val_dbl   <- abs(work_tb[[".ce_val_dbl"]])
  # CEAC monotonicity guards (NA CE_Prob_WTP preserves legacy behaviour):
  #   p >= cut at WTP <= T  =>  p >= cut at T
  #   p <  cut at WTP >= T  =>  p <  cut at T
  prob_low_ge_lgl <- work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl >= prob_cut_1L_dbl &
    (is.na(prob_wtp_dbl) | prob_wtp_dbl <= t_low_aud_1L_dbl)
  prob_low_lt_lgl <- work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl < prob_cut_1L_dbl &
    (is.na(prob_wtp_dbl) | prob_wtp_dbl >= t_low_aud_1L_dbl)

  prob_mid_ge_lgl <- work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl >= prob_cut_1L_dbl &
    (is.na(prob_wtp_dbl) | prob_wtp_dbl <= t_high_aud_1L_dbl)
  prob_mid_lt_lgl <- work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl < prob_cut_1L_dbl &
    (is.na(prob_wtp_dbl) | prob_wtp_dbl >= t_high_aud_1L_dbl)

  prob_high_ge_lgl <- work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl >= prob_cut_1L_dbl &
    (is.na(prob_wtp_dbl) | prob_wtp_dbl <= t_high_aud_1L_dbl)
  prob_high_lt_lgl <- work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl < prob_cut_1L_dbl &
    (is.na(prob_wtp_dbl) | prob_wtp_dbl >= t_high_aud_1L_dbl)

  dplyr::case_when(
    work_tb$.stat_chr == "ROI" & !is.na(work_tb$.ce_val_dbl) & work_tb$.ce_val_dbl > 1 &
      (!work_tb$.has_prob_lgl & !work_tb$.has_ce_ci_lgl) ~
      "Read paper and make judgement call, check with CM if still unsure",
    work_tb$.stat_chr == "ROI" & !is.na(work_tb$.ce_val_dbl) & work_tb$.ce_val_dbl < 1 &
      (!work_tb$.has_prob_lgl & !work_tb$.has_ce_ci_lgl) ~ "Not CE",

    work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) & work_tb$.ce_val_dbl > 0 &
      get_ci_excludes_zero(work_tb$.ce_lo_dbl, work_tb$.ce_hi_dbl) ~ "CE",
    work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) & work_tb$.ce_val_dbl < 0 &
      get_ci_excludes_zero(work_tb$.ce_lo_dbl, work_tb$.ce_hi_dbl) ~ "Not CE",
    work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) &
      get_ci_crosses_zero(work_tb$.ce_lo_dbl, work_tb$.ce_hi_dbl) ~ "Uncertain",
    work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) &
      (!work_tb$.has_prob_lgl & !work_tb$.has_ce_ci_lgl) ~ "Uncertain",

    work_tb[[".stat_chr"]] == "ICER" & work_tb[[".ce_status_chr"]] == "dominated" ~ "Not CE",
    work_tb[[".stat_chr"]] == "ICER" & is_sw_lgl & !is.na(sw_val_dbl) &
      sw_val_dbl > t_low_aud_1L_dbl ~ "CE",
    work_tb[[".stat_chr"]] == "ICER" & is_sw_lgl & !is.na(sw_val_dbl) &
      sw_val_dbl < t_low_aud_1L_dbl ~ "Not CE",
    work_tb[[".stat_chr"]] == "ICER" & is_sw_lgl ~ "Uncertain",

    work_tb[[".stat_chr"]] == "ICER" & !is_sw_lgl &
      (work_tb[[".ce_status_chr"]] == "dominant" | (!is.na(wtp_ref_dbl) & wtp_ref_dbl < t_low_aud_1L_dbl)) ~
      dplyr::case_when(
        prob_low_ge_lgl ~ "CE",
        prob_low_lt_lgl ~ "Uncertain",
        work_tb[[".has_ce_ci_lgl"]] & work_tb[[".ce_hi_dbl"]] < t_low_aud_1L_dbl ~ "CE",
        work_tb[[".has_ce_ci_lgl"]] & work_tb[[".ce_lo_dbl"]] >= t_low_aud_1L_dbl &
          work_tb[[".ce_hi_dbl"]] <= t_high_aud_1L_dbl ~ "Marginally CE",
        work_tb[[".has_ce_ci_lgl"]] & work_tb[[".ce_hi_dbl"]] > t_high_aud_1L_dbl ~ "Uncertain",
        TRUE ~ "Uncertain"
      ),

    work_tb[[".stat_chr"]] == "ICER" & !is_sw_lgl & !is.na(wtp_ref_dbl) &
      wtp_ref_dbl >= t_low_aud_1L_dbl & wtp_ref_dbl <= t_high_aud_1L_dbl ~
      dplyr::case_when(
        prob_mid_ge_lgl ~ "Marginally CE",
        prob_mid_lt_lgl ~ "Uncertain",
        work_tb[[".has_ce_ci_lgl"]] & work_tb[[".ce_lo_dbl"]] >= t_low_aud_1L_dbl &
          work_tb[[".ce_hi_dbl"]] <= t_high_aud_1L_dbl ~ "Marginally CE",
        work_tb[[".has_ce_ci_lgl"]] & work_tb[[".ce_hi_dbl"]] > t_high_aud_1L_dbl ~ "Uncertain",
        TRUE ~ "Uncertain"
      ),

    # Above AUD 96,000 branch (SW-quadrant branch sits above and NE branches exclude SW)
    work_tb[[".stat_chr"]] == "ICER" & !is_sw_lgl & !is.na(wtp_ref_dbl) & wtp_ref_dbl > t_high_aud_1L_dbl ~
      dplyr::case_when(
        is_intl_lgl & intl_gt_high_not_ce_1L_lgl ~ "Not CE",
        prob_high_lt_lgl ~ "Not CE",
        prob_high_ge_lgl ~ "Uncertain",
        work_tb[[".has_ce_ci_lgl"]] & work_tb[[".ce_lo_dbl"]] > t_high_aud_1L_dbl ~ "Not CE",
        (!(prob_high_ge_lgl | prob_high_lt_lgl) & !work_tb[[".has_ce_ci_lgl"]]) ~ "Not CE",
        TRUE ~ "Uncertain"
      ),

    TRUE ~ NA_character_
  )
}

#' Apply Section B Threshold-Free Classification Rules
#'
#' Classifies evaluations where directional cost and outcome evidence determines cost-effectiveness without a WTP threshold.
#'
#' @param work_tb Tibble of harmonised cost-effectiveness rows prepared for sequential rule classification.
#'
#' @return Character vector of Section B classifications (`NA` where deferred).
#' @export
make_sec_b_ce_chr <- function(work_tb) {
  dplyr::case_when(
    work_tb$.cost_dir_chr == "lower" & work_tb$.qaly_dir_chr == "higher" ~ "CE (Dominant)",
    work_tb$.cost_dir_chr == "lower" & work_tb$.qaly_dir_chr == "ns"     ~ "CE (cost-saving)",
    work_tb$.cost_dir_chr == "higher" & work_tb$.qaly_dir_chr == "lower" ~ "Not CE (Dominated)",
    work_tb$.cost_dir_chr == "higher" & work_tb$.qaly_dir_chr == "higher" ~
      "Check calculated ICER if >/< thresholds",
    work_tb$.cost_dir_chr == "ns" & work_tb$.qaly_dir_chr == "ns"         ~ "Uncertain",
    work_tb$.cost_dir_chr == "ns" & work_tb$.qaly_dir_chr == "higher"     ~ "CE",
    work_tb$.cost_dir_chr == "ns" & work_tb$.qaly_dir_chr == "lower"      ~ "Not CE",
    TRUE ~ NA_character_
  )
}

#' Apply Section C Non-Inferiority and Cost-Minimisation Rules
#'
#' Classifies evaluations demonstrating equivalent clinical effectiveness alongside directional cost differences.
#'
#' @param work_tb Tibble of harmonised cost-effectiveness rows prepared for sequential rule classification.
#'
#' @return Character vector of Section C classifications (`NA` where deferred).
#' @export
make_sec_c_ce_chr <- function(work_tb) {
  dplyr::case_when(
    work_tb$.ce_status_chr == "dominant"  ~ "CE",
    work_tb$.ce_status_chr == "dominated" ~ "Not CE",
    TRUE ~ "Uncertain"
  )
}

#' Apply Section D Willingness-to-Pay Threshold Classification Rules
#'
#' Applies lower, upper, and reference AUD willingness-to-pay thresholds and probabilistic cutoffs to remaining rows.
#'
#' @param work_tb Tibble of harmonised cost-effectiveness rows prepared for sequential rule classification.
#' @param base_class_chr Character vector of baseline cost-effectiveness classifications from Sections A-C.
#' @param t_low_aud_1L_dbl Numeric scalar lower willingness-to-pay threshold in AUD (e.g., 28,000 AUD/QALY).
#' @param t_high_aud_1L_dbl Numeric scalar upper willingness-to-pay threshold in AUD (e.g., 50,000 AUD/QALY).
#' @param wtp_aud_1L_dbl Numeric scalar reference willingness-to-pay threshold in AUD used for net monetary benefit evaluation.
#' @param prob_cut_1L_dbl Numeric scalar probability threshold used to classify probabilistic cost-effectiveness.
#' @param intl_gt_high_not_ce_1L_lgl Logical - classify all international
#'   results as not cost-effective when point estimate exceeds
#'   `t_high_aud_1L_dbl` (regardless of uncertainty bounds).
#'
#' @return Character vector of completed cost-effectiveness classifications.
#' @export
make_sec_d_ce_chr <- function(
    work_tb,
    base_class_chr,
    t_low_aud_1L_dbl           = 64000,
    t_high_aud_1L_dbl          = 96000,
    wtp_aud_1L_dbl             = 96000,
    prob_cut_1L_dbl            = 0.60,
    intl_gt_high_not_ce_1L_lgl = TRUE
) {
  wtp_aud_dbl <- dplyr::coalesce(work_tb$.conv_wtp_aud_dbl, work_tb$.study_wtp_aud_dbl, wtp_aud_1L_dbl)

  dplyr::case_when(
    work_tb$.is_intl_lgl & !is.na(wtp_aud_dbl) & wtp_aud_dbl > t_high_aud_1L_dbl &
      work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) &
      work_tb$.ce_val_dbl > 0 & get_ci_excludes_zero(work_tb$.ce_lo_dbl, work_tb$.ce_hi_dbl) ~
      "Read paper and make judgement call, check with CM if still unsure",
    work_tb$.is_intl_lgl & !is.na(wtp_aud_dbl) & wtp_aud_dbl > t_high_aud_1L_dbl &
      work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl >= prob_cut_1L_dbl ~
      "Judgement call, check with Cathy",
    isTRUE(intl_gt_high_not_ce_1L_lgl) &
      work_tb$.is_intl_lgl & !is.na(wtp_aud_dbl) & wtp_aud_dbl > t_high_aud_1L_dbl ~
      "Not CE",
    work_tb$.is_intl_lgl & !is.na(wtp_aud_dbl) & wtp_aud_dbl < t_high_aud_1L_dbl ~
      base_class_chr,
    TRUE ~ base_class_chr
  )
}

#' Build Side-by-Side Cohort Comparison Table
#'
#' Produces side-by-side Pooled, Australian, and International counts and CE percentages sorted by pooled volume.
#'
#' @param aus_tb Tibble of Australian cohort summary counts grouped by `key_cols_chr`.
#' @param intl_tb Tibble of international cohort summary counts grouped by `key_cols_chr`.
#' @param pool_tb Tibble of pooled cohort summary counts grouped by `key_cols_chr`.
#' @param key_cols_chr Character vector of join key column names shared across cohort summary tables.
#'
#' @return Tibble of side-by-side cohort counts and CE percentages.
#' @export
make_side_by_side_pf_tb <- function(aus_tb, intl_tb, pool_tb, key_cols_chr) {
  make_cohort_comparison_base_tb(
    aus_tb                      = aus_tb,
    intl_tb                     = intl_tb,
    pool_tb                     = pool_tb,
    key_cols_chr                = key_cols_chr,
    include_extended_pct_1L_lgl = FALSE
  ) %>%
    dplyr::arrange(dplyr::desc(.data[["Pooled_Papers"]]), dplyr::desc(.data[["Pooled_Comparisons"]]))
}

#' Track row attrition from visual_compare_tb to classified_tb (Report 1)
#'
#' @param cohort_ce_ls Output from make_cohort_ce_results_ls().
#' @param cohort_1L_chr Display label ("Australia" or "International").
#' @return Tibble of Paper_id row counts before/after collapse.
#' @export
make_stage_attrition_tb <- function(cohort_ce_ls, cohort_1L_chr) {
  vc_tb <- cohort_ce_ls$pipe_ls$visual_compare_tb
  cl_tb <- cohort_ce_ls$classified_tb

  vc_n <- vc_tb |>
    dplyr::count(.data$Paper_id, name = "Rows_Visual_Compare")
  cl_n <- cl_tb |>
    dplyr::count(.data$Paper_id, name = "Rows_Classified")

  dplyr::full_join(vc_n, cl_n, by = "Paper_id") |>
    dplyr::mutate(
      Cohort          = cohort_1L_chr,
      Rows_Visual_Compare = dplyr::coalesce(.data$Rows_Visual_Compare, 0L),
      Rows_Classified = dplyr::coalesce(.data$Rows_Classified, 0L),
      Rows_Dropped    = .data$Rows_Visual_Compare - .data$Rows_Classified
    ) |>
    dplyr::select("Cohort", "Paper_id", "Rows_Visual_Compare", "Rows_Classified", "Rows_Dropped") |>
    dplyr::arrange(dplyr::desc(.data$Rows_Dropped), .data$Paper_id)
}

#' Assemble Stage 1 Master Evaluation Bundle
#'
#' Parses Summary and Extended inputs, expands multi-horizon/subgroup results, deduplicates grain keys, and builds the reporting master table.
#'
#' @param updated_inputs_ls Named list of validated and cleaned input sheets (`summary` and `extended`).
#' @param config_ls Named pipeline configuration list created by `make_he_pipeline_config_ls()`.
#'
#' @return Named list containing `reporting_master_tb`, `ce_comparison_tb`, `dropped_papers_tb`, and diagnostic tables.
#' @export
make_stage1_master_ls <- function(
    updated_inputs_ls,
    config_ls = make_he_pipeline_config_ls()
) {
  sum_tb  <- updated_inputs_ls$summary
  if (!".summary_row_id" %in% names(sum_tb)) {
    sum_tb <- dplyr::mutate(sum_tb, .summary_row_id = dplyr::row_number())
  }
  ext_tb  <- updated_inputs_ls$extended
  is_full <- identical(config_ls$extraction_scope_chr, "full")
  ont     <- config_ls$stage1_ontology_ls %||% make_stage1_ontology_ls()
  grain_cols_chr <- config_ls$grain_cols_chr

  # 1. Detect Summary CE result column(s) dynamically (works across data cuts/price years)
  sum_ce_cols <- get_summary_ce_result_cols(sum_tb)
  if (length(sum_ce_cols) == 0L) {
    stop("Stage 1: No CE result column detected in summary sheet.", call. = FALSE)
  }

  ce_raw_vec <- if (length(sum_ce_cols) == 1L) {
    as.character(sum_tb[[sum_ce_cols[1L]]])
  } else {
    apply(sum_tb[, sum_ce_cols, drop = FALSE], 1L, function(r) {
      v <- stringr::str_squish(as.character(r))
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v) == 0L) NA_character_ else paste(v, collapse = "\n")
    })
  }

  # 2. Merge summary + available extended columns safely
  processed_tb <- sum_tb %>%
    dplyr::mutate(
      Paper_id       = as.character(.data$Paper_id),
      CE_Results_Raw = ce_raw_vec
    )

  if (!is.null(ext_tb) && nrow(ext_tb) > 0L) {
    ext_join_tb <- ext_tb %>%
      dplyr::mutate(Paper_id = as.character(.data$Paper_id))
    if ("Comparator" %in% names(ext_join_tb)) {
      ext_join_tb <- dplyr::rename(ext_join_tb, Comparator_Ext = "Comparator")
    }
    ext_keep_cols <- intersect(
      c("Paper_id", "Comparator_Ext", "Population extract", "Diagnosis",
        "Setting", "Setting_Category", "Results", "No. intervention evaluated"),
      names(ext_join_tb)
    )
    processed_tb <- dplyr::left_join(
      processed_tb,
      dplyr::select(ext_join_tb, dplyr::all_of(ext_keep_cols)),
      by = "Paper_id"
    )
  }

  for (col_nm in c("Perspective", "Evaluation methods", "Time horizon", "Intervention description")) {
    if (!col_nm %in% names(processed_tb)) processed_tb[[col_nm]] <- NA_character_
  }
  processed_tb <- dplyr::mutate(processed_tb, Study_Perspective = .data$Perspective)

  # 3. Cost & Outcome extraction from extended$Results (full mode only)
  empty_cost_tb <- tibble::tibble(Paper_id = character(), Cost_Type = character(), Cost_Value = numeric())
  empty_out_tb  <- tibble::tibble(Paper_id = character(), Outcome_Dimension = character(), Outcome_Value = numeric())

  has_ext_results <- !is.null(ext_tb) && "Results" %in% names(ext_tb) && nrow(ext_tb) > 0L

  if (is_full && has_ext_results) {
    ext_res_tb <- ext_tb %>%
      dplyr::transmute(Paper_id = as.character(.data$Paper_id), Results = .data$Results)

    cost_tb <- ext_res_tb %>%
      transform_to_extract_costs(
        source_col                   = Results,
        cost_type_patterns_ls        = ont$cost_type_patterns_ls,
        cost_terminator_patterns_chr = ont$cost_terminator_patterns_chr,
        cost_direction_patterns_ls   = ont$cost_direction_patterns_ls,
        scale_multipliers_dbl        = ont$scale_multipliers_dbl
      )

    cost_final_tb <- cost_tb %>%
      dplyr::filter(!is.na(.data$Cost_Type), .data$Cost_Status == "Numeric") %>%
      dplyr::select("Paper_id", "Cost_Type", "Cost_Value")

    outcome_tb <- ext_res_tb %>%
      dplyr::rowwise() %>%
      dplyr::mutate(
        Outcome_Blocks = list(
          get_outcome_blocks(
            text_chr                        = .data$Results,
            outcome_patterns_ls             = ont$outcome_patterns_ls,
            outcome_terminator_patterns_chr = ont$outcome_terminator_patterns_chr
          )
        )
      ) %>%
      dplyr::ungroup() %>%
      tidyr::unnest("Outcome_Blocks")

    if (nrow(outcome_tb) > 0L) {
      g_ids <- ont$outcome_grammar_paper_ids_ls
      outcome_details_tb <- outcome_tb %>%
        dplyr::mutate(
          Detected_Outcome_Dimensions = purrr::map2_chr(
            .data$Outcome_Type, .data$Outcome_Text,
            function(outcome_type_chr, outcome_text_chr) {
              det <- get_detected_dimensions(outcome_text_chr, ont$outcome_dimension_patterns_ls)
              if (is.na(det) || !nzchar(det)) outcome_type_chr else det
            }
          )
        ) %>%
        transform_to_expand_result_dimensions(
          source_col = Detected_Outcome_Dimensions,
          output_col = "Outcome_Dimension"
        ) %>%
        transform_to_extract_dimension_text(
          source_col                       = Outcome_Text,
          dimension_col                    = Outcome_Dimension,
          detected_dimensions_col          = Detected_Outcome_Dimensions,
          dimension_separator_patterns_chr = ont$result_dimension_separator_patterns_chr,
          output_col                       = "Outcome_Dimension_Text",
          result_dimension_patterns_ls     = ont$result_dimension_patterns_ls,
          result_status_patterns_ls        = ont$result_status_patterns_ls
        ) %>%
        dplyr::mutate(
          Needs_Multidimension_Fix = .data$Detected_Outcome_Dimensions %in% ont$multi_dimension_patterns_chr,
          Final_Outcome_Dimension_Text = dplyr::case_when(
            .data$Needs_Multidimension_Fix ~ purrr::map2_chr(
              .data$Outcome_Text, .data$Outcome_Dimension,
              ~ get_multidimension_outcome_text(
                outcome_text_chr                   = .x,
                outcome_dimension_chr              = .y,
                multidimension_outcome_patterns_ls = ont$multidimension_outcome_patterns_ls
              )
            ),
            TRUE ~ .data$Outcome_Dimension_Text
          )
        ) %>%
        dplyr::rowwise() %>%
        dplyr::mutate(
          Outcome_Details = list(
            get_outcome_details(
              outcome_text_chr          = .data$Final_Outcome_Dimension_Text,
              outcome_dimension_chr     = .data$Outcome_Dimension,
              outcome_value_patterns_ls = ont$outcome_value_patterns_ls
            )
          )
        ) %>%
        dplyr::ungroup() %>%
        tidyr::unnest("Outcome_Details") %>%
        dplyr::mutate(
          Is_Outcome_Ratio = validate_is_outcome_ratio(
            .data$Outcome_Text,
            outcome_ratio_patterns_chr = ont$outcome_ratio_patterns_chr
          ),
          Outcome_Grammar = dplyr::case_when(
            .data$Paper_id %in% (g_ids$Embedded_CE_Tuple      %||% character()) ~ "Embedded_CE_Tuple",
            .data$Paper_id %in% (g_ids$Clinical_Outcome_Table %||% character()) ~ "Clinical_Outcome_Table",
            .data$Paper_id %in% (g_ids$ICER_Only              %||% character()) ~ "ICER_Only",
            .data$Paper_id %in% (g_ids$Narrative              %||% character()) ~ "Narrative",
            .data$Paper_id %in% (g_ids$Non_Standard_Outcome   %||% character()) ~ "Non_Standard_Outcome",
            .data$Is_Outcome_Ratio                                              ~ "Outcome_Ratio",
            TRUE                                                                ~ "Incremental_Outcome"
          )
        )

      outcome_final_tb <- outcome_details_tb %>%
        dplyr::filter(.data$Outcome_Grammar == "Incremental_Outcome") %>%
        dplyr::select("Paper_id", "Outcome_Dimension", "Outcome_Value")
    } else {
      outcome_final_tb <- empty_out_tb
    }
  } else {
    cost_final_tb    <- empty_cost_tb
    outcome_final_tb <- empty_out_tb
  }

  # 4. Expand & parse Cost-Effectiveness results
  dim_src_cols_chr <- intersect(
    c("Statistic_Context", "CE_Pre_Item_Text", "Statistic_Text", "Outcomes"),
    c(names(processed_tb), "Statistic_Context", "CE_Pre_Item_Text", "Statistic_Text")
  )

  processed_tb <- processed_tb %>%
    transform_to_expand_pattern_b_arms(
      source_col              = CE_Results_Raw,
      perspective_patterns_ls = ont$perspective_patterns_ls,
      require_inner_persp_lgl = TRUE
    ) %>%
    transform_to_expand_perspectives(
      source_col              = CE_Results_Raw,
      perspective_patterns_ls = ont$perspective_patterns_ls,
      perspective_col         = "Result_Perspective"
    ) %>%
    transform_to_expand_pattern_b_arms(
      source_col = CE_Results_Raw
    ) %>%
    transform_to_expand_ce_statistics(
      source_col            = CE_Results_Raw,
      statistic_patterns_ls = ont$statistic_patterns_ls,
      statistic_col         = "Statistic_Type",
      statistic_text_col    = "Statistic_Text",
      original_text_col     = "Statistic_Source"
    ) %>%
    transform_to_expand_numbered_items(
      source_col        = Statistic_Text,
      item_nbr_col      = "CE_Item_Nbr",
      item_seq_col      = "CE_Item_Seq",
      item_text_col     = "CE_Item_Text",
      pre_item_text_col = "CE_Pre_Item_Text",
      post_item_text_col = "CE_Post_Item_Text",
      original_text_col = "CE_Raw"
    ) %>%
    dplyr::mutate(
      Intervention_Label = dplyr::if_else(
        !is.na(.data$CE_Item_Nbr),
        stringr::str_extract(.data$CE_Item_Text, "^[^:]+"),
        NA_character_
      )
    ) %>%
    transform_to_extract_ce_perspective(
      source_col          = CE_Item_Text,
      variants_ls         = ont$perspective_patterns_ls,
      perspective_col     = "Result_Perspective",
      original_text_col   = "CE_Item_Text_Original",
      matched_pattern_col = "Matched_Perspective"
    ) %>%
    transform_to_extract_trailing_text(
      source_col           = CE_Item_Text,
      trailing_text_col    = "CE_Trailing_Text",
      section_patterns_chr = ont$trailing_section_patterns_chr
    ) %>%
    dplyr::mutate(Has_Secondary_Block = !is.na(.data$CE_Trailing_Text)) %>%
    transform_to_expand_unnumbered_perspectives(
      source_col  = CE_Item_Text,
      variants_ls = ont$perspective_patterns_ls
    )

  # Only pass existing columns into result dimension extraction (safe when Outcomes col absent in ce_only)
  dim_syms <- rlang::syms(intersect(
    c("Statistic_Context", "CE_Pre_Item_Text", "Statistic_Text", "Outcomes"),
    names(processed_tb)
  ))

  processed_tb <- processed_tb %>%
    transform_to_extract_result_dimensions(
      source_cols                  = dim_syms,
      result_dimension_patterns_ls = ont$result_dimension_patterns_ls,
      output_col                   = "Detected_Result_Dimensions"
    ) %>%
    transform_to_expand_result_dimensions(
      source_col = Detected_Result_Dimensions,
      output_col = "Result_Dimension"
    ) %>%
    transform_to_extract_dimension_text(
      source_col                       = CE_Item_Text,
      dimension_col                    = "Result_Dimension",
      detected_dimensions_col          = "Detected_Result_Dimensions",
      dimension_separator_patterns_chr = ont$result_dimension_separator_patterns_chr,
      output_col                       = "Dimension_Text",
      result_dimension_patterns_ls     = ont$result_dimension_patterns_ls,
      result_status_patterns_ls        = ont$result_status_patterns_ls
    ) %>%
    transform_to_fill_statistic_type() %>%
    dplyr::mutate(
      Result_Dimension = dplyr::if_else(
        .data$Statistic_Type %in% c("ROI", "BCR"),
        NA_character_,
        .data$Result_Dimension
      )
    ) %>%
    transform_to_flag_complex_results(
      multi_dimension_patterns_chr = ont$multi_dimension_patterns_chr,
      horizon_patterns_ls          = ont$horizon_patterns_ls
    )

  validate_logical_flags(processed_tb$Needs_Horizon_Expansion,  flag_name_chr = "Needs_Horizon_Expansion")
  validate_logical_flags(processed_tb$Needs_Subgroup_Expansion, flag_name_chr = "Needs_Subgroup_Expansion")

  processed_tb <- processed_tb %>%
    dplyr::mutate(
      Dimension_Text = dplyr::if_else(
        .data$Statistic_Type %in% c("ROI", "BCR") & !is.na(.data$Dimension_Text),
        stringr::str_squish(stringr::str_remove(
          .data$Dimension_Text,
          stringr::regex("\\s+(?:net|cost)\\s+savings?\\s+per\\b.*$", ignore_case = TRUE)
        )),
        .data$Dimension_Text
      )
    ) %>%
    transform_to_extract_point_estimate_text(
      source_col = Dimension_Text,
      output_col = "Point_Estimate_Text"
    ) %>%
    transform_to_extract_result_status(
      source_col                = Point_Estimate_Text,
      output_col                = "Result_Status",
      result_status_patterns_ls = ont$result_status_patterns_ls,
      numeric_patterns_chr      = ont$numeric_patterns_chr
    ) %>%
    transform_to_extract_result_value(
      source_col = Point_Estimate_Text,
      status_col = Result_Status,
      output_col = "Result_Value",
      scale_col  = "Result_Value_Scale"
    ) %>%
    transform_to_extract_ci_text(source_col = Dimension_Text) %>%
    transform_to_extract_ci_values() %>%
    dplyr::mutate(
      Result_Value_Adjusted   = make_scaled_numeric_values(.data$Result_Value,   .data$Result_Value_Scale,   ont$scale_multipliers_dbl),
      CI_Lower_Value_Adjusted = make_scaled_numeric_values(.data$CI_Lower_Value, .data$CI_Lower_Value_Scale, ont$scale_multipliers_dbl),
      CI_Upper_Value_Adjusted = make_scaled_numeric_values(.data$CI_Upper_Value, .data$CI_Upper_Value_Scale, ont$scale_multipliers_dbl)
    )

  # 5. Temporal & subgroup normalization (0-row safe for new cuts)
  needs_h <- dplyr::coalesce(processed_tb$Needs_Horizon_Expansion, FALSE)
  if (any(needs_h)) {
    temporal_expanded_tb <- processed_tb %>%
      dplyr::filter(needs_h) %>%
      transform_to_expand_temporal_results(source_col = Dimension_Text, horizon_patterns_ls = ont$horizon_patterns_ls) %>%
      transform_to_extract_point_estimate_text(source_col = Expanded_Dimension_Text, output_col = "Expanded_Point_Estimate_Text") %>%
      transform_to_extract_result_status(
        source_col                = Expanded_Point_Estimate_Text,
        output_col                = "Expanded_Result_Status",
        result_status_patterns_ls = ont$result_status_patterns_ls,
        numeric_patterns_chr      = ont$numeric_patterns_chr
      ) %>%
      transform_to_extract_result_value(
        source_col = Expanded_Point_Estimate_Text,
        status_col = Expanded_Result_Status,
        output_col = "Expanded_Result_Value",
        scale_col  = "Expanded_Result_Value_Scale"
      )
    normalized_tb <- dplyr::bind_rows(dplyr::filter(processed_tb, !needs_h), temporal_expanded_tb)
  } else {
    normalized_tb <- processed_tb
  }

  normalized_tb <- normalized_tb %>%
    transform_to_normalize_time_horizons(source_col = Time_Horizon, horizon_patterns_ls = ont$horizon_patterns_ls)

  needs_sg <- dplyr::coalesce(normalized_tb$Needs_Subgroup_Expansion, FALSE)
  if (any(needs_sg)) {
    subgroup_expanded_tb <- normalized_tb %>%
      dplyr::filter(needs_sg) %>%
      transform_to_expand_categorical_results(source_col = Dimension_Text, category_patterns_ls = ont$category_patterns_ls) %>%
      transform_to_extract_point_estimate_text(source_col = Categorical_Result_Text, output_col = "Categorical_Point_Estimate_Text") %>%
      transform_to_extract_result_status(
        source_col                = Categorical_Point_Estimate_Text,
        output_col                = "Categorical_Result_Status",
        result_status_patterns_ls = ont$result_status_patterns_ls,
        numeric_patterns_chr      = ont$numeric_patterns_chr
      ) %>%
      transform_to_extract_result_value(
        source_col = Categorical_Point_Estimate_Text,
        status_col = Categorical_Result_Status,
        output_col = "Categorical_Result_Value",
        scale_col  = "Categorical_Result_Value_Scale"
      )
    final_normalized_tb <- dplyr::bind_rows(dplyr::filter(normalized_tb, !needs_sg), subgroup_expanded_tb)
  } else {
    final_normalized_tb <- normalized_tb
  }

  # Ensure optional branch columns exist before coalescing
  for (col_nm in c("Expanded_Result_Status", "Categorical_Result_Status", "Expanded_Dimension_Text",
                   "Categorical_Result_Text", "Expanded_Result_Value_Scale", "Categorical_Result_Value_Scale")) {
    if (!col_nm %in% names(final_normalized_tb)) final_normalized_tb[[col_nm]] <- NA_character_
  }
  for (col_nm in c("Expanded_Result_Value", "Categorical_Result_Value")) {
    if (!col_nm %in% names(final_normalized_tb)) final_normalized_tb[[col_nm]] <- NA_real_
  }

  final_normalized_tb <- final_normalized_tb %>%
    dplyr::mutate(
      Final_Result_Status      = dplyr::coalesce(.data$Expanded_Result_Status,      .data$Categorical_Result_Status,      .data$Result_Status),
      Final_Result_Value = dplyr::case_when(
        !is.na(.data$Expanded_Result_Status)    ~ .data$Expanded_Result_Value,
        !is.na(.data$Categorical_Result_Status) ~ .data$Categorical_Result_Value,
        TRUE                                    ~ .data$Result_Value
      ),
      Final_Result_Text        = dplyr::coalesce(.data$Expanded_Dimension_Text,     .data$Categorical_Result_Text,        .data$Point_Estimate_Text),
      Final_Result_Value_Scale = dplyr::coalesce(.data$Expanded_Result_Value_Scale, .data$Categorical_Result_Value_Scale, .data$Result_Value_Scale)
    ) %>%
    transform_to_resolved_perspectives(
      result_perspective_col       = "Result_Perspective",
      study_perspective_col        = "Study_Perspective",
      perspective_normalization_ls = ont$perspective_normalization_ls
    ) %>%
    dplyr::mutate(
      Normalized_Perspective = .data$Final_Perspective,
      CE_Item_Nbr            = dplyr::coalesce(.data$CE_Item_Nbr, .data$.Pre_Arm_Nbr),
      Intervention_Label     = dplyr::coalesce(.data$Intervention_Label, .data$.Pre_Arm_Label),
      Final_Result_Text      = dplyr::if_else(
        !is.na(.data$.Pre_Arm_Label) &
          !stringr::str_starts(dplyr::coalesce(.data$Final_Result_Text, ""), stringr::fixed(.data$.Pre_Arm_Label)),
        paste0(.data$.Pre_Arm_Label, ": ", dplyr::coalesce(.data$Final_Result_Text, "")),
        .data$Final_Result_Text
      ),
      Result_Dimension       = dplyr::if_else(.data$Statistic_Type %in% c("INMB", "NMB", "ROI", "BCR"), NA_character_, .data$Result_Dimension),
      Statistic_Type         = dplyr::case_when(
        is.na(.data$Statistic_Type) &
          dplyr::coalesce(.data$Final_Result_Status, "") %in%
          c("Numeric", "Dominant", "Dominated", "Similar") &
          stringr::str_detect(
            stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")),
            "\\b(CUA|CEA)\\b"
          ) ~ "ICER",
        is.na(.data$Statistic_Type) &
          dplyr::coalesce(.data$Final_Result_Status, "") %in%
          c("Numeric", "Dominant", "Dominated", "Similar") &
          stringr::str_detect(
            stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")),
            "\\b(CBA|ROI|BCR)\\b"
          ) ~ "BCR",
        is.na(.data$Statistic_Type) &
          dplyr::coalesce(.data$Final_Result_Status, "") %in%
          c("Numeric", "Dominant", "Dominated", "Similar") &
          stringr::str_detect(
            stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")),
            "\\b(CMA|CCA)\\b"
          ) ~ "Qualitative_CE",
        is.na(.data$Statistic_Type) &
          dplyr::coalesce(.data$Final_Result_Status, "") %in%
          c("Numeric", "Dominant", "Dominated", "Similar") &
          stringr::str_detect(
            stringr::str_to_lower(dplyr::coalesce(.data$CE_Pre_Item_Text, .data$Statistic_Text, "")),
            "\\bcost\\s+per\\b"
          ) ~ "ICER",
        TRUE ~ .data$Statistic_Type
      )
    ) %>%
    transform_to_scaled_final_results(scale_multipliers_dbl = ont$scale_multipliers_dbl) %>%
    dplyr::mutate(
      Final_Result_Text = dplyr::if_else(
        !is.na(.data$.Pre_Arm_Label) &
          !stringr::str_starts(
            dplyr::coalesce(.data$Final_Result_Text, ""),
            stringr::fixed(.data$.Pre_Arm_Label)
          ),
        paste0(.data$.Pre_Arm_Label, ": ", dplyr::coalesce(.data$Final_Result_Text, "")),
        .data$Final_Result_Text
      )
    )

  # 6. Intervention catalogue & comparison entity linkage
  int_desc_col <- intersect(c("Intervention description", "Intervention", "Intervention_Description"), names(sum_tb))[1L]
  if (!is.na(int_desc_col)) {
    int_src_tb <- sum_tb %>%
      dplyr::mutate(
        Paper_id           = as.character(.data$Paper_id),
        .int_desc_tmp      = as.character(.data[[int_desc_col]]),
        .persp_tmp         = if ("Perspective" %in% names(sum_tb)) as.character(.data$Perspective) else NA_character_
      )
    intervention_unit_tb <- int_src_tb %>%
      transform_to_expand_numbered_items(
        source_col    = .int_desc_tmp,
        item_nbr_col  = "Intervention_Nbr",
        item_text_col = "Intervention_Text"
      ) %>%
      dplyr::mutate(Intervention_Label = stringr::str_trim(.data$Intervention_Text))

    intervention_catalogue_tb <- intervention_unit_tb %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::mutate(Intervention_ID = dplyr::row_number()) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        Paper_id                      = .data$Paper_id,
        .summary_row_id               = as.integer(.data$.summary_row_id),
        Intervention_ID               = .data$Intervention_ID,
        Intervention_Text             = stringr::str_squish(.data$Intervention_Text),
        Intervention_Label_Normalized = stringr::str_squish(stringr::str_remove(stringr::str_to_lower(.data$Intervention_Text), ":$"))
      ) %>%
      dplyr::distinct()
  } else {
    intervention_unit_tb <- tibble::tibble(Paper_id = character(), .summary_row_id = integer(), Intervention_Text = character())
    intervention_catalogue_tb <- tibble::tibble(
      Paper_id = character(), .summary_row_id = integer(), Intervention_ID = integer(),
      Intervention_Text = character(), Intervention_Label_Normalized = character()
    )
  }

  # Gate 1 diagnostic: intervention count vs expected
  intervention_qa_tb <- if (!is.null(ext_tb) && "No. intervention evaluated" %in% names(ext_tb)) {
    intervention_unit_tb %>%
      dplyr::count(.data$Paper_id, name = "Extracted_Interventions") %>%
      dplyr::left_join(
        ext_tb %>% dplyr::transmute(Paper_id = as.character(.data$Paper_id), Expected_Interventions = .data$`No. intervention evaluated`),
        by = "Paper_id"
      ) %>%
      dplyr::mutate(Difference = .data$Extracted_Interventions - .data$Expected_Interventions) %>%
      dplyr::arrange(.data$Difference)
  } else {
    tibble::tibble()
  }

  result_label_tb <- final_normalized_tb %>%
    dplyr::mutate(
      Result_Entity_Label     = purrr::map_chr(.data$Final_Result_Text, get_result_intervention_label),
      Result_Label_Normalized = stringr::str_squish(stringr::str_remove(stringr::str_to_lower(.data$Result_Entity_Label), ":$")),
      Result_Entity_Type      = purrr::map_chr(.data$Result_Entity_Label, make_result_classification)
    )

  link_failures_tb <- result_label_tb %>%
    dplyr::left_join(
      dplyr::select(intervention_catalogue_tb, "Paper_id", "Intervention_ID", "Intervention_Label_Normalized") %>%
        dplyr::distinct(.data$Paper_id, .data$Intervention_Label_Normalized, .keep_all = TRUE),
      by = c("Paper_id", "Result_Label_Normalized" = "Intervention_Label_Normalized")
    ) %>%
    dplyr::filter(is.na(.data$Intervention_ID), !is.na(.data$Result_Label_Normalized)) %>%
    dplyr::select("Paper_id", "Result_Entity_Label", "Final_Result_Text") %>%
    dplyr::distinct()

  comp_rows_tb <- dplyr::filter(result_label_tb, .data$Result_Entity_Type == "Comparison")
  if (nrow(comp_rows_tb) > 0L) {
    comparison_unit_tb <- comp_rows_tb %>%
      dplyr::mutate(Comparison_Components = purrr::map(.data$Result_Entity_Label, get_comparison_components)) %>%
      tidyr::unnest_wider("Comparison_Components")
  } else {
    comparison_unit_tb <- tibble::tibble(
      Paper_id = character(), Final_Result_Text = character(),
      Comparison_Intervention_Label = character(), Comparison_Comparator_Label = character()
    )
  }

  comparison_catalogue_tb <- comparison_unit_tb %>%
    dplyr::distinct(.data$Paper_id, .data$Comparison_Intervention_Label, .data$Comparison_Comparator_Label)

  comparison_link_tb <- comparison_unit_tb %>%
    dplyr::transmute(
      Paper_id = .data$Paper_id,
      Final_Result_Text = .data$Final_Result_Text,
      Comparison_Intervention_Label = .data$Comparison_Intervention_Label,
      Comparison_Comparator_Label   = .data$Comparison_Comparator_Label,
      Linkage_Status = dplyr::if_else(!is.na(.data$Comparison_Comparator_Label), "Explicit_Comparison", "Requires_Metadata_Linkage")
    ) %>%
    dplyr::distinct(.data$Paper_id, .data$Final_Result_Text, .keep_all = TRUE)

  no_colon_curr_pat_1L_chr <- "^[A-Za-z][A-Za-z0-9 ()/-]*\\$[0-9][0-9,]*(?:\\.[0-9]+)?\\z"
  intervention_link_tb <- result_label_tb %>%
    dplyr::mutate(
      .res_txt_trim_chr  = trimws(dplyr::coalesce(.data$Final_Result_Text, "")),
      .has_colon_lgl     = stringr::str_detect(.data$.res_txt_trim_chr, ":"),
      .no_colon_curr_lgl = !.data$.has_colon_lgl &
        grepl(no_colon_curr_pat_1L_chr, .data$.res_txt_trim_chr, perl = TRUE)
    ) %>%
    dplyr::filter(
      .data$Result_Entity_Type == "Intervention",
      !is.na(.data$Result_Entity_Label),
      .data$.has_colon_lgl | .data$.no_colon_curr_lgl,
      !stringr::str_detect(
        stringr::str_to_lower(.data$Result_Entity_Label),
        "^(?:compared\\s+to|versus|vs\\.?|relative\\s+to|against|base\\s*case|primary|sensitivity|scenario|model|overall|total|unknown)\\b"
      )
    ) %>%
    dplyr::transmute(
      Paper_id                    = .data$Paper_id,
      Final_Result_Text           = .data$Final_Result_Text,
      Explicit_Intervention_Label = dplyr::if_else(
        .data$.no_colon_curr_lgl,
        stringr::str_squish(sub("\\s*\\$[0-9][0-9,]*(?:\\.[0-9]+)?\\z", "", .data$Result_Entity_Label, perl = TRUE)),
        .data$Result_Entity_Label
      )
    ) %>%
    dplyr::distinct(.data$Paper_id, .data$Final_Result_Text, .keep_all = TRUE)

  metadata_units_paper_tb <- intervention_catalogue_tb %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      Paper_Metadata_Interventions = paste(sort(unique(.data$Intervention_Text)), collapse = " | "),
      Paper_N_Interventions        = dplyr::n_distinct(.data$Intervention_Text),
      .groups = "drop"
    )

  metadata_units_row_tb <- intervention_catalogue_tb %>%
    dplyr::filter(!is.na(.data$.summary_row_id)) %>%
    dplyr::group_by(.data$Paper_id, .data$.summary_row_id) %>%
    dplyr::summarise(
      Row_Metadata_Interventions = paste(sort(unique(.data$Intervention_Text)), collapse = " | "),
      Row_N_Interventions        = dplyr::n_distinct(.data$Intervention_Text),
      .groups = "drop"
    )
# >>> INSERT Marker <<<

  comparator_metadata_tb <- if (!is.null(ext_tb) && "Comparator" %in% names(ext_tb)) {
    ext_tb %>% dplyr::transmute(Paper_id = as.character(.data$Paper_id), Comparator_Metadata = as.character(.data$Comparator)) %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  } else if ("Comparator" %in% names(sum_tb)) {
    sum_tb %>% dplyr::transmute(Paper_id = as.character(.data$Paper_id), Comparator_Metadata = as.character(.data$Comparator)) %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  } else {
    tibble::tibble(Paper_id = character(), Comparator_Metadata = character())
  }

  # 7. Assemble & deduplicate economic evaluation units (preserving .summary_row_id & CE_Item_Nbr)
  has_sum_row_id  <- ".summary_row_id" %in% names(final_normalized_tb)
  has_ce_item_nbr <- "CE_Item_Nbr" %in% names(final_normalized_tb)

  economic_evaluation_unit_tb <- final_normalized_tb %>%
    dplyr::filter(!is.na(.data$Statistic_Type)) %>%
    transform_to_extract_ce_probability(source_col = Final_Result_Text) %>%
    dplyr::transmute(
      .summary_row_id = if (has_sum_row_id) as.integer(.data$.summary_row_id) else NA_integer_,
      CE_Item_Nbr = if (has_ce_item_nbr) as.character(.data$CE_Item_Nbr) else NA_character_,
      Paper_id        = .data$Paper_id,
      Evaluation_Method         = .data$`Evaluation methods`,
      Perspective               = .data$Normalized_Perspective,
      Time_Horizon              = .data$Time_Horizon,
      Outcome_Measure           = .data$Result_Dimension,
      Statistic_Type            = .data$Statistic_Type,
      Cost_Effectiveness_Value  = .data$Final_Result_Value,
      Cost_Effectiveness_Status = .data$Final_Result_Status,
      CI_Lower_Value_Adjusted   = .data$CI_Lower_Value_Adjusted,
      CI_Upper_Value_Adjusted   = .data$CI_Upper_Value_Adjusted,
      CI_Lower_Status           = .data$CI_Lower_Status,
      CI_Upper_Status           = .data$CI_Upper_Status,
      CE_Probability            = .data$CE_Probability,
      CE_Prob_WTP               = .data$CE_Prob_WTP,
      Final_Result_Text         = .data$Final_Result_Text
    ) %>%
    dplyr::left_join(comparison_link_tb,      by = c("Paper_id", "Final_Result_Text")) %>%
    dplyr::left_join(intervention_link_tb,    by = c("Paper_id", "Final_Result_Text")) %>%
    dplyr::left_join(metadata_units_row_tb,   by = c("Paper_id", ".summary_row_id")) %>%
    dplyr::left_join(metadata_units_paper_tb, by = "Paper_id") %>%
    dplyr::left_join(comparator_metadata_tb,  by = "Paper_id") %>%
    dplyr::mutate(
      Metadata_Interventions = dplyr::coalesce(.data$Row_Metadata_Interventions, .data$Paper_Metadata_Interventions),
      .n_row_int             = dplyr::coalesce(.data$Row_N_Interventions, .data$Paper_N_Interventions, 1L),
      Final_Intervention = dplyr::case_when(
        !is.na(.data$Comparison_Intervention_Label) ~ .data$Comparison_Intervention_Label,
        .data$.n_row_int > 1L & !is.na(.data$Explicit_Intervention_Label) ~ .data$Explicit_Intervention_Label,
        TRUE ~ .data$Metadata_Interventions
      ),
      Final_Comparator   = dplyr::coalesce(.data$Comparison_Comparator_Label,   .data$Comparator_Metadata),
      Evaluation_Assembly_Mode = dplyr::case_when(
        !is.na(.data$Comparison_Comparator_Label) ~ "Explicit_Comparison",
        .data$.n_row_int > 1L & !is.na(.data$Explicit_Intervention_Label) ~ "Explicit_Intervention",
        stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "^\\$|^Dominant|^Dominated") ~ "Result_Only",
        TRUE ~ "Metadata_Linkage"
      )
    )

  economic_evaluation_unit_deduplicated_tb <- economic_evaluation_unit_tb %>%
    transform_to_deduplicated_units(grain_cols_chr = grain_cols_chr)

  # 8. Attach Costs & Outcomes (full mode only; clean typed NAs in ce_only mode)
  if (is_full && nrow(cost_final_tb) > 0L) {
    cost_selection_tb <- cost_final_tb %>%
      dplyr::mutate(
        Cost_Priority = dplyr::case_when(
          .data$Cost_Type == "Total_Cost"                  ~ 1L,
          .data$Cost_Type == "Healthcare_Utilisation_Cost" ~ 2L,
          .data$Cost_Type == "Mean_Cost"                   ~ 3L,
          .data$Cost_Type == "Intervention_Cost"           ~ 4L,
          TRUE                                             ~ 99L
        )
      ) %>%
      dplyr::arrange(.data$Paper_id, .data$Cost_Priority) %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::slice(1L) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        Paper_id               = .data$Paper_id,
        Incremental_Cost       = .data$Cost_Value,
        Incremental_Cost_Type  = .data$Cost_Type,
        Cost_Attachment_Method = dplyr::if_else(.data$Cost_Type == "Total_Cost", "Preferred_Total_Cost", "Fallback_NonTotalCost")
      )

    cost_linkage_elig_tb <- comparison_catalogue_tb %>%
      dplyr::count(.data$Paper_id, name = "Comparisons") %>%
      dplyr::left_join(dplyr::count(cost_final_tb, .data$Paper_id, name = "Costs"), by = "Paper_id") %>%
      dplyr::mutate(Cost_Linkage_Method = dplyr::if_else(!is.na(.data$Costs) & .data$Comparisons == 1L & .data$Costs == 1L, "Sequence", "Default"))

    cost_sequence_attached_tb <- comparison_catalogue_tb %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::mutate(Comparison_Seq = dplyr::row_number()) %>%
      dplyr::ungroup() %>%
      dplyr::inner_join(
        cost_final_tb %>%
          dplyr::semi_join(dplyr::filter(cost_linkage_elig_tb, .data$Cost_Linkage_Method == "Sequence"), by = "Paper_id") %>%
          dplyr::group_by(.data$Paper_id) %>%
          dplyr::mutate(Comparison_Seq = dplyr::row_number()) %>%
          dplyr::ungroup() %>%
          dplyr::select("Paper_id", "Comparison_Seq", "Cost_Type", "Cost_Value"),
        by = c("Paper_id", "Comparison_Seq")
      ) %>%
      dplyr::transmute(
        Paper_id                      = .data$Paper_id,
        Comparison_Intervention_Label = .data$Comparison_Intervention_Label,
        Comparison_Comparator_Label   = .data$Comparison_Comparator_Label,
        Incremental_Cost              = .data$Cost_Value,
        Incremental_Cost_Type         = .data$Cost_Type,
        Cost_Attachment_Method        = "Sequence_Linkage"
      )

    master_candidate_tb <- economic_evaluation_unit_deduplicated_tb %>%
      transform_to_attached_costs(
        cost_sequence_attached_tb = cost_sequence_attached_tb,
        cost_selection_default_tb = cost_selection_tb,
        cost_unit_cols_chr        = ont$cost_unit_cols_chr
      ) %>%
      transform_to_attached_outcomes(
        outcome_final_tb      = outcome_final_tb,
        outcome_unit_cols_chr = ont$outcome_unit_cols_chr
      )
  } else {
    master_candidate_tb <- economic_evaluation_unit_deduplicated_tb %>%
      dplyr::mutate(
        Incremental_Cost       = NA_real_,
        Incremental_Cost_Type  = NA_character_,
        Cost_Attachment_Method = NA_character_,
        Incremental_Outcome    = NA_real_
      )
  }

  # Optional corpus-specific Joinability tags (none hardcoded)
  if (!is.null(ont$joinability_overrides_tb) && nrow(ont$joinability_overrides_tb) > 0L) {
    master_candidate_tb <- dplyr::left_join(
      master_candidate_tb,
      dplyr::mutate(ont$joinability_overrides_tb, Paper_id = as.character(.data$Paper_id)),
      by = "Paper_id"
    ) %>%
      dplyr::mutate(Joinability = dplyr::coalesce(.data$Joinability, "Likely_Joinable"))
  } else {
    master_candidate_tb <- dplyr::mutate(master_candidate_tb, Joinability = "Likely_Joinable")
  }

  master_candidate_tb <- master_candidate_tb %>%
    dplyr::mutate(
      Economic_Tuple_Completeness = dplyr::case_when(
        .data$Joinability == "Intervention_Resolution_Required" ~ "Requires_Intervention_Resolution",
        !is.na(.data$Incremental_Cost) & !is.na(.data$Incremental_Outcome) ~ "Complete",
        !is.na(.data$Incremental_Cost) &  is.na(.data$Incremental_Outcome) ~ "Cost_And_CE_Only",
        is.na(.data$Incremental_Cost) & !is.na(.data$Incremental_Outcome) ~ "Outcome_And_CE_Only",
        TRUE ~ "Cost_Effectiveness_Only"
      )
    )

  # 9. Paper metadata & reporting master table (guard optional columns absent in new/ce_only cuts)
  sum_meta_opt_cols <- c(
    "Quality", "Year of pricing & Discounting", "Evaluation methods",
    "Time horizon", "Perspective", "Lead author (Year)"
  )
  sum_meta_tb <- sum_tb
  for (col_nm in sum_meta_opt_cols) {
    if (!col_nm %in% names(sum_meta_tb)) sum_meta_tb[[col_nm]] <- NA_character_
  }

  paper_metadata_tb <- if (!is.null(ext_tb) && nrow(ext_tb) > 0L) {
    ext_meta_opt_cols <- c(
      "Author_Year", "Country", "Year_of_Pricing", "Population extract",
      "Diagnosis", "Setting_Category", "Study design (Cleaned)", "Intervention_Category"
    )
    ext_meta_tb <- ext_tb
    for (col_nm in ext_meta_opt_cols) {
      if (!col_nm %in% names(ext_meta_tb)) ext_meta_tb[[col_nm]] <- NA_character_
    }
    make_paper_metadata_tb(extended_tb = ext_meta_tb, summary_tb = sum_meta_tb)
  } else {
    sum_stub_ext_tb <- sum_meta_tb %>%
      dplyr::mutate(Paper_id = as.character(.data[["Paper_id"]])) %>%
      dplyr::distinct(.data[["Paper_id"]], .keep_all = TRUE)
    for (col_nm in c(
      "Author_Year", "Country", "Year_of_Pricing", "Population extract",
      "Diagnosis", "Setting_Category", "Study design (Cleaned)", "Intervention_Category"
    )) {
      if (!col_nm %in% names(sum_stub_ext_tb)) sum_stub_ext_tb[[col_nm]] <- NA_character_
    }
    make_paper_metadata_tb(extended_tb = sum_stub_ext_tb, summary_tb = sum_meta_tb)
  }

  reporting_master_tb <- make_reporting_master_tb(
    master_candidate_tb = master_candidate_tb,
    paper_metadata_tb   = paper_metadata_tb,
    grain_cols_chr      = grain_cols_chr
  )

  # 10. Extended vs. Summary CE source comparison (feeds Gate 1 & transform_to_chosen_ce_source)
  ce_comparison_tb <- if (has_ext_results) {
    ext_ce_s1_tb <- get_ce_results_from_extended_tb(extended_tb = ext_tb)
    make_ce_source_comparison_tb(master_tb = reporting_master_tb, extended_ce_tb = ext_ce_s1_tb)
  } else {
    NULL
  }

  sum_ce_diag_cols <- grep("cost[- ]effectiveness|icer", names(sum_tb), ignore.case = TRUE, value = TRUE)
  dropped_papers_tb <- sum_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::anti_join(
      dplyr::distinct(reporting_master_tb, Paper_id = as.character(.data$Paper_id)),
      by = "Paper_id"
    ) %>%
    dplyr::select(dplyr::any_of(c("Paper_id", "Lead author (Year)", "Evaluation methods", sum_ce_diag_cols))) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)

  list(
    master_tb        = reporting_master_tb,
    ce_comparison_tb = ce_comparison_tb,
    stage1_diag_ls   = list(
      intervention_qa_tb = intervention_qa_tb,
      link_failures_tb   = link_failures_tb,
      cost_final_tb      = cost_final_tb,
      outcome_final_tb   = outcome_final_tb,
      dropped_papers_tb  = dropped_papers_tb
    )
  )
}

#' Build Stage 1 Parsing and Normalisation Ontology
#'
#' Defines regex patterns for perspectives, statistics, outcomes, statuses, time horizons, and unit multipliers.
#'
#' @param outcome_grammar_paper_ids_ls Optional named list of `Paper_id` vectors assigned to specific multi-outcome parsing grammars.
#' @param joinability_overrides_tb Optional tibble mapping `Paper_id` values to explicit Stage 1 `Joinability` labels.
#'
#' @return Named list of Stage 1 ontology patterns and lookup tables.
#' @export
make_stage1_ontology_ls <- function(
    outcome_grammar_paper_ids_ls = list(
      Embedded_CE_Tuple      = character(),
      Clinical_Outcome_Table = character(),
      ICER_Only              = character(),
      Narrative              = character(),
      Non_Standard_Outcome   = character()
    ),
    joinability_overrides_tb = NULL
) {
  perspective_patterns_ls <- list(
    Healthcare = c(
      "Healthcare perspective:", "Healthcare sector perspective:", "Healthcare sector:",
      "Health sector perspective:", "Health sector:", "Health-care perspective:", "Healthcare:"
    ),
    Payer = c(
      "Healthcare payer:",
      "Health-care payer:",
      "Payer perspective:",
      "Payer:",
      "Australian Government (third-party payer of healthcare services)"
    ),
    Societal = c(
      "Partial societal perspective:", "Societal perspective:",
      "Partial societal:", "Societal:", "Sococietal:"
    )
  )

  perspective_normalization_ls <- lapply(perspective_patterns_ls, function(x) stringr::str_remove_all(x, ":"))
  perspective_normalization_ls$Healthcare <- unique(c(perspective_normalization_ls$Healthcare, "Healthcare", "Healthcare (assumed)"))
  perspective_normalization_ls$Societal   <- unique(c(perspective_normalization_ls$Societal,   "Societal", "Partial societal"))

  list(
    cost_unit_cols_chr    = c("Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon"),
    outcome_unit_cols_chr = c("Final_Intervention", "Final_Comparator", "Time_Horizon"),

    cost_type_patterns_ls = list(
      Total_Cost                  = c("incremental costs (total)", "incremental costs", "incremental cost"),
      Healthcare_Utilisation_Cost = c("incremental costs (healthcare utilisation)"),
      Intervention_Cost           = c("intervention cost:", "intervention cost per participant"),
      Cost_Saving                 = c("cost savings"),
      Mean_Cost                   = c("mean cost")
    ),
    cost_terminator_patterns_chr = c(
      "incremental outcomes", "incremental qaly", "incremental qalys",
      "incremental daly", "incremental dalys", "icer", "inmb", "nmb", "roi",
      "probability cost-effective"
    ),
    cost_direction_patterns_ls = list(
      Negative = c("cost savings", "cost-saving", "cost saving", "saving", "savings", "saved", "lower", "less costly", "less"),
      Positive = c("higher", "more costly", "more expensive", "increase", "increased")
    ),
    scale_multipliers_dbl = c(billion = 1e9, million = 1e6),

    outcome_dimension_patterns_ls = list(
      QALY    = c("qaly", "qalys"),
      DALY    = c("daly", "dalys"),
      HONOS   = c("honos"),
      PSP     = c("psp point", "psp points"),
      MDE_DAY = c("mde day", "mde days", "major depressive episode", "major depressive episodes"),
      RELAPSE = c("relapse", "relapse case", "relapse cases"),
      K10     = c("k10"),
      MADRS   = c("madrs")
    ),
    outcome_terminator_patterns_chr = c("icer", "inmb", "nmb", "roi", "probability cost-effective"),
    outcome_patterns_ls = list(
      QALY    = c("incremental qalys gained:", "incremental qaly gained:", "incremental qalys:", "incremental qaly:"),
      DALY    = c("incremental dalys averted:", "incremental daly averted:", "incremental dalys:", "incremental daly:"),
      Outcome = c("incremental outcomes:", "incremental outcome:", "outcome:")
    ),
    outcome_value_patterns_ls = list(
      QALY    = "[-\u2212+]?[0-9,.]+\\s+QALYs?",
      DALY    = "[-\u2212+]?[0-9,.]+\\s+DALYs?",
      HONOS   = "[-\u2212+]?[0-9,.]+",
      MDE_DAY = "[-\u2212+]?[0-9,.]+\\s+mde\\s+days?",
      PSP     = "[-\u2212+]?[0-9,.]+\\s+PSP",
      RELAPSE = "[-\u2212+]?[0-9,.]+\\s+relapse",
      K10     = "[-\u2212+]?[0-9,.]+\\s+at\\s+[0-9]+\\s+months|[-\u2212+]?[0-9,.]+\\s+point"
    ),
    outcome_ratio_patterns_chr = c("cost per", "incremental cost per", "icer"),
    multidimension_outcome_patterns_ls = list(
      QALY = "qaly", DALY = "daly", HONOS = "honos",
      MDE_DAY = "mde day", PSP = "psp", RELAPSE = "relapse", K10 = "k10"
    ),
    outcome_grammar_paper_ids_ls = outcome_grammar_paper_ids_ls,

    perspective_patterns_ls      = perspective_patterns_ls,
    perspective_normalization_ls = perspective_normalization_ls,
    statistic_patterns_ls = list(
      ICER = c("ICER =", "ICER:", "ICER - "),
      INMB = c("INMB"),
      NMB  = c(
        "Incremental NMB:", "NMB =",
        "Net benefit:", "Net benefit (societal):", "Net benefit (healthcare):"
      ),
      ROI  = c("ROI:"),
      BCR  = c(
        "BCR =", "BCR:", "BCR - ",
        "BCR (healthcare):", "BCR (societal):",
        "Cost-benefit ratio:"
      )
    ),
    trailing_section_patterns_chr = c("Incremental NMB:", "ICER - "),
    result_dimension_patterns_ls = list(
      QALY    = c("qaly gained", "qaly lost"),
      DALY    = c("daly averted"),
      K10     = c("point decreased on k10", "k10"),
      MADRS   = c("madrs point"),
      PSP     = c("psp point"),
      RELAPSE = c("relapse case avoided"),
      MDE_DAY = c("mde day averted")
    ),
    result_dimension_separator_patterns_chr = c("\\s+and\\s+", "\\s*&\\s*", "\\s*;\\s*"),
    result_status_patterns_ls = list(
      Dominated = c("dominated"),
      Dominant  = c("dominant", "cost-saving per", "cost saving per"),
      # Replace Similar inside result_status_patterns_ls (lines [64:66])
      Similar = c(
        "no significant difference",
        "no significant differences",
        "non-inferior",
        "noninferior",
        "non-inferiority",
        "noninferiority",
        "equivalent",
        "equivalence",
        "cost-neutral",
        "cost neutral"
      )
    ),
    numeric_patterns_chr         = c("\\$\\s*[0-9]", "[-\u2212]?[0-9]+(?:\\.[0-9]+)?"),
    multi_dimension_patterns_chr = c("QALY; DALY", "QALY; PSP", "QALY; RELAPSE", "DALY; MDE_DAY"),
    horizon_patterns_ls = list(
      `3-month` = c("3-month", "3 month"),
      `6-month` = c("6mth", "6-month", "6 month"),
      `1-year`  = c("1 year", "1-year", "1yr", "1 yr"),
      `31-year` = c("31 year", "31-year")
    ),
    category_patterns_ls     = list(Distress = c("high distress", "low distress")),
    joinability_overrides_tb = joinability_overrides_tb
  )
}

#' Build Stage 1 Diagnostic Triage Bundle
#'
#' Summarises dropped papers, parsing coverage, and grain conflicts from Stage 1 outputs.
#'
#' @param pipe_ls Named list of intermediate Stage 1-4 pipeline objects.
#' @param raw_data_ls Named list of raw ingested input sheets (typically `summary` and `extended`).
#'
#' @return Named list of Stage 1 triage tables.
#' @export
make_stage1_triage_ls <- function(pipe_ls, raw_data_ls) {
  master_tb <- pipe_ls$stage1_ls$master_tb
  sum_tb    <- pipe_ls$updated_inputs_ls$summary %||% raw_data_ls$summary
  diag_ls   <- pipe_ls$review_gates$gate1_ontology_and_grain$stage1_diag_ls
  ce_cmp_tb <- pipe_ls$stage1_ls$ce_comparison_tb
  grain_tb  <- pipe_ls$stage1_ls$grain_audit_tb

  # Detect summary CE column(s) for inspecting dropped papers
  sum_ce_cols <- grep("cost[- ]effectiveness|icer", names(sum_tb), ignore.case = TRUE, value = TRUE)
  sum_keep    <- intersect(c("Paper_id", "Evaluation methods", "Perspective", "Time horizon", sum_ce_cols), names(sum_tb))

  # 1. Silently dropped papers (present in summary, 0 rows in Stage 1 master)
  dropped_papers_tb <- sum_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::anti_join(
      dplyr::distinct(master_tb, Paper_id = as.character(.data$Paper_id)),
      by = "Paper_id"
    ) %>%
    dplyr::select(dplyr::all_of(sum_keep))

  # 2. Unparsed or status/value-mismatched CE rows
  unparsed_ce_tb <- master_tb %>%
    dplyr::filter(
      is.na(.data$Cost_Effectiveness_Status) |
        .data$Cost_Effectiveness_Status %in% c("Unparsed", "Unknown", "Missing") |
        (.data$Cost_Effectiveness_Status == "Numeric" & is.na(.data$Cost_Effectiveness_Value))
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Statistic_Type", "Outcome_Measure", "Perspective", "Time_Horizon",
      "Cost_Effectiveness_Status", "Cost_Effectiveness_Value", "Final_Result_Text"
    )))

  # 3. Missing core grain fields (NA Outcome_Measure on ICER, or NA Perspective)
  missing_grain_fields_tb <- master_tb %>%
    dplyr::filter(
      is.na(.data$Perspective) |
        (.data$Statistic_Type %in% c("ICER", "ICUR") & is.na(.data$Outcome_Measure))
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Statistic_Type", "Outcome_Measure", "Perspective",
      "Time_Horizon", "Cost_Effectiveness_Status", "Final_Result_Text"
    )))

  # 4. Suspect unexpanded text (multiple currency amounts, bullets, or multiple horizons in 1 unit)
  unexpanded_text_suspects_tb <- master_tb %>%
    dplyr::mutate(
      .txt          = dplyr::coalesce(as.character(.data$Final_Result_Text), ""),
      .n_currency   = stringr::str_count(.data$.txt, "(?:\\$|AUD|USD|GBP|EUR|CAD|NZD|\u00a3|\u20ac)\\s*-?\\d"),
      .has_multi_yr = stringr::str_count(.data$.txt, "(?i)\\b\\d+\\s*[- ]?(?:year|yr|month|mo|week|wk)s?\\b") >= 2L,
      .has_list_sep = stringr::str_detect(.data$.txt, "(?:^|\\n)\\s*(?:[a-d]\\)|[\u2022\\-\\*])\\s+|;\\s*(?:\\$|AUD|USD|ICER|Dominant)"),
      Suspect_Reason = dplyr::case_when(
        .data$.n_currency >= 3L ~ "3+_Currency_Values_In_Single_Unit",
        .data$.has_multi_yr     ~ "Multiple_Time_Horizons_In_Single_Unit",
        .data$.has_list_sep     ~ "Unsplit_Bullet_Or_Semicolon_Items",
        TRUE                    ~ NA_character_
      )
    ) %>%
    dplyr::filter(!is.na(.data$Suspect_Reason)) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Suspect_Reason", "Statistic_Type", "Outcome_Measure",
      "Perspective", "Time_Horizon", "Cost_Effectiveness_Value", "Final_Result_Text"
    )))

  # 5. Entity linkage fallbacks (Result_Only or pipe-concatenated intervention metadata)
  linkage_fallback_tb <- master_tb %>%
    dplyr::filter(
      dplyr::coalesce(.data$Evaluation_Assembly_Mode, "") == "Result_Only" |
        stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\|")
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Evaluation_Assembly_Mode", "Final_Intervention",
      "Final_Comparator", "Final_Result_Text"
    )))

  # 6. Intervention count mismatches (Extracted vs Expected)
  intervention_mismatch_tb <- if (!is.null(diag_ls$intervention_qa_tb) &&
                                  nrow(diag_ls$intervention_qa_tb) > 0L &&
                                  "Difference" %in% names(diag_ls$intervention_qa_tb)) {
    dplyr::filter(diag_ls$intervention_qa_tb, is.na(.data$Difference) | .data$Difference != 0L)
  } else {
    tibble::tibble()
  }

  # 7. Summary vs Extended CE source disagreements (full mode)
  ce_disagreements_tb <- if (!is.null(ce_cmp_tb) && nrow(ce_cmp_tb) > 0L) {
    status_col <- intersect(c("Comparison_Status", "Agreement_Status", "Status"), names(ce_cmp_tb))[1L]
    if (!is.na(status_col)) {
      dplyr::filter(ce_cmp_tb, !stringr::str_detect(dplyr::coalesce(as.character(.data[[status_col]]), ""), "(?i)agree|match|same|only"))
    } else {
      ce_cmp_tb
    }
  } else {
    tibble::tibble()
  }

  summary_counts_tb <- tibble::tribble(
    ~Triage_Check,                        ~Count, ~Inspect_Slot,
    "Silently Dropped Papers",            nrow(dropped_papers_tb),          "dropped_papers_tb",
    "Unparsed / NA CE Values",            nrow(unparsed_ce_tb),             "unparsed_ce_tb",
    "Missing Perspective or ICER Outcome",nrow(missing_grain_fields_tb),    "missing_grain_fields_tb",
    "Suspect Unexpanded Multi-Unit Text", nrow(unexpanded_text_suspects_tb),"unexpanded_text_suspects_tb",
    "Entity Linkage Fallbacks",           nrow(linkage_fallback_tb),        "linkage_fallback_tb",
    "Intervention Count Mismatches",      nrow(intervention_mismatch_tb),   "intervention_mismatch_tb",
    "Grain Key Collisions",               if (is.null(grain_tb)) 0L else nrow(grain_tb), "grain_audit_tb",
    "Summary vs Extended CE Conflicts",   nrow(ce_disagreements_tb),        "ce_disagreements_tb"
  )

  list(
    summary_counts_tb           = summary_counts_tb,
    dropped_papers_tb           = dropped_papers_tb,
    unparsed_ce_tb              = unparsed_ce_tb,
    missing_grain_fields_tb     = missing_grain_fields_tb,
    unexpanded_text_suspects_tb = unexpanded_text_suspects_tb,
    linkage_fallback_tb         = linkage_fallback_tb,
    intervention_mismatch_tb    = intervention_mismatch_tb,
    link_failures_tb            = diag_ls$link_failures_tb %||% tibble::tibble(),
    grain_audit_tb              = grain_tb %||% tibble::tibble(),
    ce_disagreements_tb         = ce_disagreements_tb
  )
}

#' Resolve Study-Level Currency and Price Year Metadata
#'
#' Extracts and reconciles currency codes and price years across Summary, Extended, and manual override sources.
#'
#' @param he_pipe_ls Named list of upstream Stage 1-3 health-economic pipeline objects.
#' @param raw_data_ls Named list of raw ingested input sheets (typically `summary` and `extended`).
#' @param manual_overrides_tb Optional tibble of manual currency or price-year overrides keyed by `Paper_id`.
#' @param target_price_year_int Integer scalar target price year for inflation and PPP harmonisation (default `2024L`).
#' @param pub_year_fallback_lag_int Integer scalar lag (in years) subtracted from `Publication_Year` when inferring a fallback price year.
#' @param min_valid_year_int Integer scalar lower bound for valid extracted price years.
#' @param max_valid_year_int Integer scalar upper bound for valid extracted price years.
#'
#' @return Tibble of resolved study currency and price-year metadata keyed by `Paper_id`.
#' @export
make_study_meta_tb <- function(
    he_pipe_ls,
    raw_data_ls = NULL,
    manual_overrides_tb = NULL,
    target_price_year_int = 2024L,
    pub_year_fallback_lag_int = 1L,
    min_valid_year_int = 1990L,
    max_valid_year_int = as.integer(format(Sys.Date(), "%Y"))
) {
  m_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id))

  first_non_na <- function(x) {
    v <- as.character(x)
    v <- v[!is.na(v) & nzchar(stringr::str_squish(v))]
    if (length(v) == 0L) NA_character_ else v[1L]
  }

  canon_curr <- get_canonical_currency_chr

  country_to_curr <- function(ctry) {
    cc_tb <- get_canonical_country_curr_tb()
    xl <- stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(ctry), "")))
    cc_tb$Currency_Code[match(xl, cc_tb$Alias_Key)]
  }

  # Resolve semicolon/comma-separated countries (e.g. "United Kingdom; Australia" + GBP -> "United Kingdom")
  resolve_primary_country <- function(ctry_raw, curr_code) {
    if (is.na(ctry_raw) || !nzchar(stringr::str_squish(ctry_raw))) return(NA_character_)
    parts <- stringr::str_squish(unlist(stringr::str_split(ctry_raw, "[;,/]")))
    parts <- parts[nzchar(parts)]
    if (length(parts) <= 1L) return(parts[1L])
    if (!is.na(curr_code) && nzchar(curr_code)) {
      part_currs <- country_to_curr(parts)
      hits <- parts[!is.na(part_currs) & part_currs == curr_code]
      if (length(hits) >= 1L) return(hits[1L])
    }
    parts[1L]
  }

  # Parse structured pricing strings like "2018-19 AUD\r\nNo discount", "2010/2011", "2017 (GBP)", "NR (assumed 2010)"
  parse_pricing_field <- function(txt) {
    if (is.na(txt) || !nzchar(stringr::str_squish(txt))) {
      return(list(year = NA_integer_, curr = NA_character_, assumed = FALSE))
    }
    # Use first line when multiline (e.g. "2018-19 AUD\r\n5%") so discount line is ignored
    first_ln <- stringr::str_squish(stringr::str_split(txt, "[\\r\\n]+")[[1L]][1L])
    assumed  <- stringr::str_detect(txt, "(?i)assumed|\\*")

    # Extract embedded currency code if present
    curr_hit <- stringr::str_extract(
      first_ln,
      "(?i)\\b(AUD|USD|GBP|EUR|CAD|NZD|CHF|SEK|NOK|DKK|JPY|KRW|SGD|HKD|CNY|INR|ZAR|BRL|MXN|PLN|CZK|HUF|ILS|TRY)\\b"
    )
    if (is.na(curr_hit)) {
      curr_hit <- dplyr::case_when(
        stringr::str_detect(first_ln, "\u00a3")           ~ "GBP",
        stringr::str_detect(first_ln, "\u20ac")           ~ "EUR",
        stringr::str_detect(first_ln, "(?i)AU\\$|A\\$") ~ "AUD",
        stringr::str_detect(first_ln, "(?i)US\\$")   ~ "USD",
        TRUE                                         ~ NA_character_
      )
    }

    # Check financial year range first (e.g. 2018-19, 2018-19, 2010/2011, 2013-2014) -> end year
    fy_m <- stringr::str_match(first_ln, "(199\\d|20[0-2]\\d)\\s*[-/\u2013\u2014]\\s*(199\\d|20[0-2]\\d|\\d{2})")
    yr <- NA_integer_
    if (!is.na(fy_m[1L, 1L])) {
      y1 <- as.integer(fy_m[1L, 2L])
      y2_raw <- fy_m[1L, 3L]
      y2 <- if (nchar(y2_raw) == 2L) {
        cand <- as.integer(paste0(substr(as.character(y1), 1L, 2L), y2_raw))
        if (cand < y1) cand + 100L else cand
      } else {
        as.integer(y2_raw)
      }
      yr <- if (!is.na(y2) && y2 >= y1 && (y2 - y1) <= 2L) y2 else y1
    } else {
      y_str <- stringr::str_extract(first_ln, "(199\\d|20[0-2]\\d)")
      if (!is.na(y_str)) yr <- as.integer(y_str)
    }

    if (!is.na(yr) && (yr < min_valid_year_int || yr > max_valid_year_int)) yr <- NA_integer_
    list(year = yr, curr = canon_curr(curr_hit), assumed = assumed)
  }

  # 1. Base metadata from master_ci_tb
  ctry_col <- intersect(c("Country", "Study_Country", "Setting_Country"), names(m_tb))[1L]
  auth_col <- intersect(c("Author_Year", "Citation", "Study_Label"), names(m_tb))[1L]

  base_tb <- m_tb %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      Author_Year = if (!is.na(auth_col)) first_non_na(.data[[auth_col]]) else NA_character_,
      Country_Raw = if (!is.na(ctry_col)) first_non_na(.data[[ctry_col]]) else NA_character_,
      .groups     = "drop"
    ) %>%
    dplyr::mutate(
      Publication_Year = suppressWarnings(as.integer(stringr::str_extract(.data$Author_Year, "(199\\d|20[0-2]\\d)")))
    )

  # 2. Extract coded pricing fields from raw_data_ls$summary and raw_data_ls$extended
  extract_sheet_pricing <- function(df, col_candidates, prefix) {
    empty_tb <- tibble::tibble(Paper_id = character())
    empty_tb[[paste0(prefix, "_Raw")]]  <- character()
    empty_tb[[paste0(prefix, "_Year")]] <- integer()
    empty_tb[[paste0(prefix, "_Curr")]] <- character()
    if (is.null(df) || nrow(df) == 0L) return(empty_tb)

    id_col <- intersect(c("Paper_id", "paper_id", "PAPER_ID"), names(df))[1L]
    pr_col <- intersect(col_candidates, names(df))[1L]
    if (is.na(id_col) || is.na(pr_col)) return(empty_tb)

    sub_tb <- df %>%
      dplyr::transmute(
        Paper_id = as.character(.data[[id_col]]),
        .raw     = as.character(.data[[pr_col]])
      ) %>%
      dplyr::filter(!is.na(.data$Paper_id), nzchar(.data$Paper_id)) %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::summarise(.raw = first_non_na(.data$.raw), .groups = "drop")

    parsed_ls <- lapply(sub_tb$.raw, parse_pricing_field)
    out <- tibble::tibble(Paper_id = sub_tb$Paper_id)
    out[[paste0(prefix, "_Raw")]]  <- sub_tb$.raw
    out[[paste0(prefix, "_Year")]] <- vapply(parsed_ls, `[[`, integer(1L), "year")
    out[[paste0(prefix, "_Curr")]] <- vapply(parsed_ls, `[[`, character(1L), "curr")
    out
  }

  sum_df <- if (is.list(raw_data_ls) && "summary" %in% names(raw_data_ls))  raw_data_ls$summary  else NULL
  ext_df <- if (is.list(raw_data_ls) && "extended" %in% names(raw_data_ls)) raw_data_ls$extended else NULL

  sum_pr_tb <- extract_sheet_pricing(
    sum_df,
    c("Year of pricing & Discounting", "Year_of_Pricing", "Price_Year", "Costing_Year"),
    "Sum"
  )
  ext_pr_tb <- extract_sheet_pricing(
    ext_df,
    c("Year_of_Pricing", "Year of pricing & Discounting", "Price_Year", "Costing_Year"),
    "Ext"
  )

  # 3. Canonicalised native currencies from qa_audit_tb
  qa_curr_tb <- if (!is.null(he_pipe_ls$qa_audit_tb)) {
    he_pipe_ls$qa_audit_tb %>%
      dplyr::mutate(
        Paper_id = as.character(.data$Paper_id),
        .qa_curr = canon_curr(dplyr::coalesce(
          if ("Ext_Cost_Currency" %in% names(.)) as.character(.data$Ext_Cost_Currency) else NA_character_,
          if ("Ext_CE_Currency" %in% names(.))   as.character(.data$Ext_CE_Currency)   else NA_character_
        ))
      ) %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::summarise(.qa_curr = first_non_na(.data$.qa_curr), .groups = "drop")
  } else {
    tibble::tibble(Paper_id = character(), .qa_curr = character())
  }

  # 4. Combine with clear priority + cross-check Summary vs Extended price year
  out_tb <- base_tb %>%
    dplyr::left_join(ext_pr_tb, by = "Paper_id") %>%
    dplyr::left_join(sum_pr_tb, by = "Paper_id") %>%
    dplyr::left_join(qa_curr_tb, by = "Paper_id") %>%
    dplyr::mutate(
      .prelim_curr = dplyr::coalesce(.data$Sum_Curr, .data$Ext_Curr, .data$.qa_curr),
      Country = mapply(resolve_primary_country, .data$Country_Raw, .data$.prelim_curr, USE.NAMES = FALSE),
      .ctry_curr = country_to_curr(.data$Country),
      Source_Currency = canon_curr(dplyr::coalesce(.data$Sum_Curr, .data$Ext_Curr, .data$.qa_curr, .data$.ctry_curr)),
      Currency_Source = dplyr::case_when(
        !is.na(.data$Sum_Curr)   ~ "Summary_Pricing_Col",
        !is.na(.data$Ext_Curr)   ~ "Extended_Pricing_Col",
        !is.na(.data$.qa_curr)   ~ "Extended_Text",
        !is.na(.data$.ctry_curr) ~ "Country_Default",
        TRUE                     ~ "Missing"
      ),
      Source_Price_Year = dplyr::coalesce(
        .data$Ext_Year,
        .data$Sum_Year,
        dplyr::if_else(!is.na(.data$Publication_Year), pmax(min_valid_year_int, .data$Publication_Year - as.integer(pub_year_fallback_lag_int)), NA_integer_)
      ),
      Price_Year_Source = dplyr::case_when(
        !is.na(.data$Ext_Year) ~ "Extended_Year_of_Pricing",
        !is.na(.data$Sum_Year) ~ "Summary_Year_of_Pricing",
        !is.na(.data$Publication_Year) ~ sprintf("Fallback_Pub_Year_Minus_%d", pub_year_fallback_lag_int),
        TRUE ~ "Missing"
      ),
      Price_Year_Evidence = dplyr::case_when(
        !is.na(.data$Ext_Year) ~ .data$Ext_Raw,
        !is.na(.data$Sum_Year) ~ stringr::str_squish(stringr::str_replace_all(.data$Sum_Raw, "[\\r\\n]+", " | ")),
        TRUE                   ~ .data$Author_Year
      ),
      Price_Year_Mismatch_Lgl = !is.na(.data$Ext_Year) & !is.na(.data$Sum_Year) &
        abs(.data$Ext_Year - .data$Sum_Year) > 0L
    ) %>%
    dplyr::select(
      "Paper_id", "Author_Year", "Publication_Year",
      "Country", "Country_Raw",
      "Source_Currency", "Currency_Source",
      "Source_Price_Year", "Price_Year_Source", "Price_Year_Evidence",
      "Ext_Year", "Sum_Year", "Price_Year_Mismatch_Lgl"
    )

  # 5. Optional manual overrides
  if (!is.null(manual_overrides_tb) && nrow(manual_overrides_tb) > 0L) {
    ov <- manual_overrides_tb %>%
      dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)

    out_tb <- out_tb %>%
      dplyr::left_join(ov %>% dplyr::rename_with(~ paste0(".ov_", .x), -"Paper_id"), by = "Paper_id")

    if (".ov_Country" %in% names(out_tb)) {
      out_tb$Country <- dplyr::coalesce(as.character(out_tb$.ov_Country), out_tb$Country)
    }
    if (".ov_Source_Currency" %in% names(out_tb)) {
      has_c <- !is.na(out_tb$.ov_Source_Currency)
      out_tb$Source_Currency[has_c] <- canon_curr(out_tb$.ov_Source_Currency[has_c])
      out_tb$Currency_Source[has_c] <- "Manual_Override"
    }
    if (".ov_Source_Price_Year" %in% names(out_tb)) {
      has_y <- !is.na(out_tb$.ov_Source_Price_Year)
      out_tb$Source_Price_Year[has_y]   <- as.integer(out_tb$.ov_Source_Price_Year[has_y])
      out_tb$Price_Year_Source[has_y]   <- "Manual_Override"
      out_tb$Price_Year_Evidence[has_y] <- "Manual_Override"
    }
    out_tb <- dplyr::select(out_tb, -dplyr::starts_with(".ov_"))
  }

  out_tb
}

#' Build Styled 9-Column Summary Table
#'
#' Formats classified comparisons into a compact 9-column table with cell shading metadata.
#'
#' @param classified_tb Tibble of cost-effectiveness evaluations containing `CE_Classification` and metadata columns.
#'
#' @return Tibble with 9 display columns and internal shading helper columns.
#' @export
make_styled_9col_tb <- function(classified_tb) {
  prep_tb <- make_styled_catalogue_dt(classified_tb, uncertain_is_none_1L_lgl = FALSE)

  classified_tb %>%
    dplyr::transmute(
      Paper_id                  = get_vec_typed(., "Paper_id", "character"),
      Author                    = prep_tb$.author_parsed,
      Publication_Year          = prep_tb$.yr_parsed,
      Intervention              = get_vec_typed(., "Final_Intervention", "character"),
      Comparator                = get_vec_typed(., "Final_Comparator", "character"),
      Time_Horizon              = get_vec_typed(., "Time_Horizon", "character"),
      Cost                      = get_vec_typed(., "Incremental_Cost", "numeric"),
      Outcome                   = get_vec_typed(., "Incremental_Outcome", "numeric"),
      Cost_Effectiveness_Result = prep_tb$.ce_result,
      .cost_shade               = prep_tb$.cost_shade,
      .out_shade                = prep_tb$.out_shade,
      .ce_shade                 = prep_tb$.ce_shade,
      .ce_class_label           = prep_tb$.ce_class
    )
}

#' Prepare Shared Author, Result, and Shading Columns for Styled Tables
#'
#' Parses author names and publication years, formats cost-effectiveness results, and computes CI/CE cell shading classes.
#'
#' @param tb Input tibble to transform or prepare.
#' @param uncertain_is_none_1L_lgl Logical scalar; whether uncertain cost-effectiveness classifications should receive `"none"` shading rather than `"red_mod"`.
#'
#' @return Tibble of parsed author/year, formatted CE result, and shading class columns.
#' @keywords internal
make_styled_catalogue_dt <- function(
    tb,
    uncertain_is_none_1L_lgl = FALSE
) {
  author_yr_chr <- dplyr::coalesce(
    get_vec_typed(tb, "Author_Year", "character"),
    get_vec_typed(tb, "Author_Year_meta", "character"),
    ""
  )

  author_parsed_chr <- dplyr::coalesce(
    get_vec_typed(tb, ".author_parsed", "character"),
    get_vec_typed(tb, "Author", "character"),
    stringr::str_trim(stringr::str_remove(author_yr_chr, "[,\\s(]*\\b(19|20)\\d{2}\\b.*$"))
  )

  yr_parsed_int <- dplyr::coalesce(
    get_vec_typed(tb, ".yr_parsed", "integer"),
    get_vec_typed(tb, "Publication_Year", "integer"),
    suppressWarnings(as.integer(stringr::str_extract(author_yr_chr, "\\b(19|20)\\d{2}\\b")))
  )

  ce_status_chr <- get_vec_typed(tb, "Cost_Effectiveness_Status", "character")
  ce_val_num    <- get_vec_typed(tb, "Cost_Effectiveness_Value", "numeric")
  ce_res_chr    <- dplyr::coalesce(
    get_vec_typed(tb, ".ce_result", "character"),
    dplyr::case_when(
      ce_status_chr %in% c("Dominant", "Dominated") ~ ce_status_chr,
      !is.na(ce_val_num) ~ as.character(signif(ce_val_num, 5)),
      TRUE ~ dplyr::coalesce(ce_status_chr, NA_character_)
    )
  )

  cost_lo_num <- get_vec_typed(tb, "Cost_CI_Lower", "numeric")
  cost_hi_num <- get_vec_typed(tb, "Cost_CI_Upper", "numeric")
  out_lo_num  <- get_vec_typed(tb, "Outcome_CI_Lower", "numeric")
  out_hi_num  <- get_vec_typed(tb, "Outcome_CI_Upper", "numeric")
  class_chr   <- get_vec_typed(tb, "CE_Classification", "character")

  ce_shade_chr <- if (isTRUE(uncertain_is_none_1L_lgl)) {
    dplyr::case_when(
      class_chr %in% c("CE", "CE (Dominant)", "CE (cost-saving)") ~ "green_high",
      class_chr == "Marginally CE"                                  ~ "green_mod",
      class_chr %in% c("Not CE", "Not CE (Dominated)")              ~ "red_high",
      is.na(class_chr) | !nzchar(class_chr) |
        stringr::str_detect(class_chr, stringr::regex("uncertain", ignore_case = TRUE)) ~ "none",
      TRUE                                                          ~ "red_mod"
    )
  } else {
    dplyr::case_when(
      class_chr %in% c("CE", "CE (Dominant)", "CE (cost-saving)") ~ "green_high",
      class_chr == "Marginally CE"                                  ~ "green_mod",
      class_chr %in% c("Not CE", "Not CE (Dominated)")              ~ "red_high",
      !is.na(class_chr) & nzchar(class_chr)                         ~ "red_mod",
      TRUE                                                          ~ "none"
    )
  }

  tibble::tibble(
    .author_parsed = author_parsed_chr,
    .yr_parsed     = yr_parsed_int,
    .ce_result     = ce_res_chr,
    .ce_class      = class_chr,
    .cost_shade    = dplyr::case_when(
      !is.na(cost_lo_num) & !is.na(cost_hi_num) &
        cost_lo_num < 0 & cost_hi_num < 0 ~ "green_high",
      !is.na(cost_lo_num) & !is.na(cost_hi_num) &
        cost_lo_num > 0 & cost_hi_num > 0 ~ "red_high",
      TRUE ~ "none"
    ),
    .out_shade     = dplyr::case_when(
      !is.na(out_lo_num) & !is.na(out_hi_num) &
        out_lo_num > 0 & out_hi_num > 0 ~ "green_high",
      !is.na(out_lo_num) & !is.na(out_hi_num) &
        out_lo_num < 0 & out_hi_num < 0 ~ "red_high",
      TRUE ~ "none"
    ),
    .ce_shade      = ce_shade_chr
  )
}

#' Build Styled HTML Catalogue Table
#'
#' Formats the full export catalogue with PF taxonomy columns and cell shading classes for HTML rendering.
#'
#' @param classified_tb Tibble of cost-effectiveness evaluations containing `CE_Classification` and metadata columns.
#'
#' @return Tibble formatted for styled HTML catalogue output.
#' @export
make_styled_html_tb <- function(classified_tb) {
  exp_tb  <- make_export_catalogue_tb(classified_tb)
  prep_tb <- make_styled_catalogue_dt(exp_tb, uncertain_is_none_1L_lgl = TRUE)

  exp_tb %>%
    dplyr::transmute(
      # 1. PF concepts & population groups
      PF_Category      = get_vec_typed(., "Class_PF_Category", "character"),
      SPT_Code         = get_vec_typed(., "Class_SPT_Code", "character"),
      Population       = get_vec_typed(., "Class_Population", "character"),
      Population_Age   = get_vec_typed(., "Class_Pop_Age_Code", "character"),
      Population_Other = get_vec_typed(., "Class_Pop_Other_Code", "character"),
      Severity         = get_vec_typed(., "Class_Severity_Code", "character"),
      Disorder         = get_vec_typed(., "Class_Disorder_Code", "character"),

      # 2. Intervention (preferencing rich description) & comparator
      Intervention = get_vec_typed(., "Intervention_Rich", "character"),
      Comparator   = get_vec_typed(., "Final_Comparator", "character"),

      # 3. Cost / outcomes / cost-effectiveness results
      Time_Horizon              = get_vec_typed(., "Time_Horizon", "character"),
      Cost                      = get_vec_typed(., "Incremental_Cost", "numeric"),
      Outcome                   = get_vec_typed(., "Incremental_Outcome", "numeric"),
      Cost_Effectiveness_Result = prep_tb$.ce_result,
      CE_Classification         = prep_tb$.ce_class,

      # 4. Paper ID & author information
      Paper_id         = get_vec_typed(., "Paper_id", "character"),
      Author           = prep_tb$.author_parsed,
      Publication_Year = prep_tb$.yr_parsed,

      # Hidden styling columns
      .cost_shade = prep_tb$.cost_shade,
      .out_shade  = prep_tb$.out_shade,
      .ce_shade   = prep_tb$.ce_shade
    )
}

#' Build Interactive Summary DataTable Widget
#'
#' Renders a searchable, paginated `DT::datatable` widget for summary tables.
#'
#' @param summary_tb Tibble representing the Summary extraction sheet or a cohort summary table.
#' @param page_len_int Integer scalar number of rows per page in the summary DataTable.
#'
#' @return An `htmlwidgets` `datatables` object.
#' @export
make_summary_dt <- function(summary_tb, page_len_int = 25L) {
  DT::datatable(
    summary_tb,
    filter = "top",
    extensions = "Buttons",
    options = list(
      pageLength = page_len_int,
      deferRender = TRUE,
      dom = "Bfrtip",
      buttons = list("copy", "csv", "excel", "colvis"),
      scrollX = TRUE
    ),
    rownames = FALSE
  )
}

#' Summarise Unique Values in an Auxiliary Vector
#'
#' Collapses unique non-empty values in `vec` into a single delimited summary string.
#'
#' @param vec Vector of values to summarise into a compact text string.
#' @param sep_1L Scalar character separator used when collapsing unique non-missing values.
#'
#' @return Scalar character string of collapsed unique values (or `NA_character_`).
#' @export
make_summary_of_extra_col <- function(vec, sep_1L = "; ") {
  vals <- unique(stats::na.omit(stringr::str_squish(as.character(vec))))
  vals <- vals[nzchar(vals) & !vals %in% c("NA", "\u2014", "-")]
  if (length(vals) == 0L) "\u2014" else paste(vals, collapse = sep_1L)
}

#' Build a Word OOXML paragraph with a cached, auto-numbered SEQ Table caption
#'
#' @param caption_1L Descriptive caption text (without table number prefix).
#' @param seq_num_1L_int Fallback integer displayed immediately on open
#'   (updated automatically by Word when fields are refreshed).
#' @param bookmark_1L Unique ASCII bookmark name (max 40 chars).
#' @param caption_style_1L Word `styleId` (e.g., `"Caption"`).
#' @param seq_id_1L Word SEQ field identifier (default `"Table"`).
#' @param pre_label_1L Text before the sequence number (e.g., `"Table 1-"`).
#' @param post_label_1L Text after the sequence number (default `": "`;
#'   pass `" "` to omit the colon).
#' @param bkm_id_1L_int Unique numeric OOXML bookmark ID.
#' @return Scalar character string containing a raw OpenXML block.
#' @export
make_table_caption_ooxml_chr <- function(
    caption_1L,
    seq_num_1L_int,
    bookmark_1L,
    caption_style_1L = "Caption",
    seq_id_1L        = "Table",
    pre_label_1L     = "Table 1-",
    post_label_1L    = ": ",
    bkm_id_1L_int    = 9000L + as.integer(seq_num_1L_int),
    seq_restart_1L_lgl = FALSE
) {
  escape_xml_chr <- function(x) {
    x <- gsub("&", "&amp;",  as.character(x), fixed = TRUE)
    x <- gsub("<", "&lt;",   x, fixed = TRUE)
    x <- gsub(">", "&gt;",   x, fixed = TRUE)
    gsub('"', "&quot;", x, fixed = TRUE)
  }

  bkm_clean_1L <- substr(gsub("[^A-Za-z0-9_]", "_", bookmark_1L), 1L, 40L)
  if (!grepl("^[A-Za-z]", bkm_clean_1L)) bkm_clean_1L <- paste0("t_", bkm_clean_1L)

  xml_1L <- paste0(
    '<w:p>',
    '<w:pPr>',
    '<w:pStyle w:val="', escape_xml_chr(caption_style_1L), '"/>',
    '<w:keepNext/>',
    '</w:pPr>',
    '<w:bookmarkStart w:id="', as.integer(bkm_id_1L_int), '" w:name="', bkm_clean_1L, '"/>',
    '<w:r><w:t xml:space="preserve">', escape_xml_chr(pre_label_1L), '</w:t></w:r>',
    '<w:r><w:fldChar w:fldCharType="begin"/></w:r>',
    '<w:r><w:instrText xml:space="preserve"> SEQ ', escape_xml_chr(seq_id_1L), ' \\* ARABIC ',
    if (isTRUE(seq_restart_1L_lgl)) '\\r 1 ' else '',
    '</w:instrText></w:r>',
    '<w:r><w:fldChar w:fldCharType="separate"/></w:r>',
    '<w:r><w:t>', as.integer(seq_num_1L_int), '</w:t></w:r>',
    '<w:r><w:fldChar w:fldCharType="end"/></w:r>',
    '<w:r><w:t xml:space="preserve">', escape_xml_chr(post_label_1L), escape_xml_chr(stringr::str_squish(caption_1L)), '</w:t></w:r>',
    '<w:bookmarkEnd w:id="', as.integer(bkm_id_1L_int), '"/>',
    '</w:p>'
  )

  paste0("\n\n```{=openxml}\n", xml_1L, "\n```\n\n")
}

#' Make 4-tier record-set filter bar synced to a DataTables widget
#' @param table_id_1L_chr `elementId` of the target `DT::datatable()`.
#' @param tier_counts_ls Named list with integer counts `interv`, `primary`, `priority`, `all`.
#' @param default_tier_1L_chr Initially active tier (`"interv"`, `"primary"`, `"priority"`, `"all"`).
#' @param tier_col_name_1L_chr Hidden column containing space-separated tier tokens.
#' @param bar_label_1L_chr Short label displayed left of the buttons.
#' @return `htmltools::tags$div` tier switcher bar.
#' @export
make_tier_filter_bar_html <- function(table_id_1L_chr,
                                      tier_counts_ls,
                                      default_tier_1L_chr  = "interv",
                                      tier_col_name_1L_chr = "Record_Tier_Key",
                                      bar_label_1L_chr     = "Record set:") {
  tiers_meta <- list(
    list(key = "interv",   token = "T0_INTERVENTION", label = "1 per Intervention", count = tier_counts_ls[["interv"]]),
    list(key = "primary",  token = "T1_PRIMARY",      label = "1 per Comparison",   count = tier_counts_ls[["primary"]]),
    list(key = "priority", token = "T2_PRIORITY",     label = "Priority",           count = tier_counts_ls[["priority"]]),
    list(key = "all",      token = "T3_ALL",          label = "All Records",        count = tier_counts_ls[["all"]])
  )

  btns <- lapply(tiers_meta, function(tm) {
    is_act <- identical(default_tier_1L_chr, tm[["key"]])
    cls    <- if (is_act) "vr-pill active" else "vr-pill"
    oc <- sprintf(
      "window.valApplyTierFilter(this, %s, %s, %s)",
      as.character(jsonlite::toJSON(table_id_1L_chr,      auto_unbox = TRUE)),
      as.character(jsonlite::toJSON(tm[["token"]],        auto_unbox = TRUE)),
      as.character(jsonlite::toJSON(tier_col_name_1L_chr, auto_unbox = TRUE))
    )
    htmltools::tags[["button"]](
      type = "button",
      class = cls,
      onclick = oc,
      tm[["label"]],
      if (!is.null(tm[["count"]])) htmltools::tags[["span"]](class = "vr-pill-count", as.character(tm[["count"]])) else NULL
    )
  })

  htmltools::tags[["div"]](
    class = "vr-filter-bar",
    htmltools::tags[["span"]](class = "vr-filter-label", bar_label_1L_chr),
    btns
  )
}


#' Audit Unmatched Extended Cost and Outcome Candidates
#'
#' Identifies Extended sheet cost or outcome candidates that were not linked to any master evaluation row.
#'
#' @param master_ci_tb Tibble of master evaluations augmented with matched cost/outcome bounds and QA flags.
#' @param ext_cost_out_tb Tibble of cost and outcome candidate results parsed from the Extended sheet.
#'
#' @return Tibble of unmatched Extended candidates with diagnostic context.
#' @export
make_unmatched_ext_audit_tb <- function(master_ci_tb, ext_cost_out_tb) {
  attached_lines_chr <- unique(stats::na.omit(c(
    stringr::str_remove(master_ci_tb$Matched_Cost_Ext_Text, "^\\[[^\\]]+\\]\\s*"),
    stringr::str_remove(master_ci_tb$Matched_Outcome_Ext_Text, "^\\[[^\\]]+\\]\\s*")
  )))

  ext_cost_out_tb %>%
    dplyr::filter(
      !is.na(.data$Ext_Point_Estimate) |
        !is.na(.data$Ext_CI_Lower_Status) |
        !is.na(.data$Ext_CI_Upper_Status)
    ) %>%
    dplyr::filter(!(.data$Ext_Metric_Text %in% attached_lines_chr)) %>%
    dplyr::select(
      "Paper_id", "Metric_Type", "Ext_Perspective", "Ext_Time_Horizon",
      "Ext_Intervention", "Ext_Comparator", "Ext_Outcome_Measure",
      "Ext_Point_Estimate", "Ext_CI_Lower", "Ext_CI_Upper", "Ext_Metric_Text"
    )
}


#' Build the Value Catalogue Data Bundle
#'
#' Filters Australian HQ healthcare/payer CUA/CBA/ROI studies, prepares
#' intervention-level descriptive profiles, Value in Mind scorecard cells,
#' International HQ CE and Clinical Effectiveness context summaries, and
#' 3-way Index lookup tables.
#'
#' @param aus_hq_tb Australian high-quality economic evaluations tibble.
#' @param itl_hq_tb International high-quality economic evaluations tibble.
#' @param eff_long_tb Harmonized effectiveness evidence tibble (`eff_b_ls[["eff_long_tb"]]`).
#' @param codebook_tb Codebook tibble (`b_ls[["codebook_tb"]]`).
#' @param drop_excluded_1L_lgl Drop out-of-scope PF categories (e.g., Medications & procedures)?
#' @param repeat_multi_pf_pages_1L_lgl If `FALSE` (default), each intervention gets
#'   one page under its primary PF sub-category and is cross-listed in the PF Index.
#' @return Named list ready to save as `.rds` and render via `value_catalogue.Rmd`.
#' @export
make_value_catalogue_bundle_ls <- function(
    aus_hq_tb,
    itl_hq_tb,
    eff_long_tb,
    codebook_tb                 = NULL,
    drop_excluded_1L_lgl        = TRUE,
    repeat_multi_pf_pages_1L_lgl = FALSE,
    nc_xlsx_1L                   = NULL,
    name_map_tb                  = NULL,
    conflict_policy_1L_chr       = c("drop", "keep"),
    algo_verdict_col_1L_chr      = c("CE_Algo_Fixed", "CE_Classification_Algo"),
    marginal_ce_policy_1L_chr    = c("strict", "compatible"),
    conflict_scope_1L_chr        = c("comparison", "intervention"),
    apply_conflict_to_intl_1L_lgl = TRUE
) {
  conflict_policy_1L_chr    <- match.arg(conflict_policy_1L_chr)
  algo_verdict_col_1L_chr   <- match.arg(algo_verdict_col_1L_chr)
  marginal_ce_policy_1L_chr <- match.arg(marginal_ce_policy_1L_chr)
  conflict_scope_1L_chr     <- match.arg(conflict_scope_1L_chr)
  clean_chr <- function(x) {
    stringr::str_squish(gsub("[\r\n]+", " ", dplyr::coalesce(as.character(x), "")))
  }
  fix_sev_typos <- function(x) {
    stringr::str_replace_all(x, c("\\bSYPMTOMS\\b" = "SYMPTOMS", "\\bDIAGOSED\\b" = "DIAGNOSED"))
  }

  # 1. Deduplicate Australian & International HQ cohorts
  aus_dedup_tb <- transform_to_dedup_vc_ee_tb(
    tb                           = aus_hq_tb,
    perspectives_chr             = c("Healthcare", "Payer"),
    cua_cba_roi_only_1L_lgl      = TRUE,
    one_ee_type_per_study_1L_lgl = TRUE
  )

  intl_dedup_tb <- transform_to_dedup_vc_ee_tb(
    tb                           = itl_hq_tb,
    perspectives_chr             = NULL,
    cua_cba_roi_only_1L_lgl      = FALSE,
    one_ee_type_per_study_1L_lgl = FALSE
  )

  aus_dropped_tb  <- tibble::tibble()
  intl_dropped_tb <- tibble::tibble()

  if (identical(conflict_policy_1L_chr, "drop")) {
    aus_cf_ls <- transform_to_filter_vc_conflicts_ls(
      tb                        = aus_dedup_tb,
      cohort_1L                 = "Australia",
      algo_verdict_col_1L_chr   = algo_verdict_col_1L_chr,
      marginal_ce_policy_1L_chr = marginal_ce_policy_1L_chr,
      conflict_scope_1L_chr     = conflict_scope_1L_chr
    )
    aus_dedup_tb   <- aus_cf_ls[["kept_tb"]]
    aus_dropped_tb <- aus_cf_ls[["dropped_tb"]]

    if (isTRUE(apply_conflict_to_intl_1L_lgl)) {
      intl_cf_ls <- transform_to_filter_vc_conflicts_ls(
        tb                        = intl_dedup_tb,
        cohort_1L                 = "International",
        algo_verdict_col_1L_chr   = algo_verdict_col_1L_chr,
        marginal_ce_policy_1L_chr = marginal_ce_policy_1L_chr,
        conflict_scope_1L_chr     = "comparison"
      )
      intl_dedup_tb   <- intl_cf_ls[["kept_tb"]]
      intl_dropped_tb <- intl_cf_ls[["dropped_tb"]]
    }
  }


  # 2. Harmonize PF taxonomy & attach PF Parent Hierarchy
  harmonize_with_pf <- function(df, id_col_1L) {
    df_id <- df %>%
      dplyr::mutate(
        !!id_col_1L := dplyr::row_number(),
        Class_PF_Category = clean_chr(.data[["Class_PF_Category"]]),
        Class_SPT_Code    = clean_chr(.data[["Class_SPT_Code"]])
      ) %>%
      transform_to_harmonize_pf_taxonomy() %>%
      dplyr::mutate(
        PF_All_Cats = dplyr::coalesce(dplyr::na_if(.data[["Class_PF_Category"]], ""), "Other"),
        PF_Category = .data[["PF_All_Cats"]]
      ) %>%
      tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
      dplyr::mutate(PF_Category = dplyr::coalesce(dplyr::na_if(clean_chr(.data[["PF_Category"]]), ""), "Other")) %>%
      add_pf_parent_hierarchy_tb(drop_excluded_1L_lgl = drop_excluded_1L_lgl)
    df_id
  }

  aus_pf_long_tb  <- harmonize_with_pf(aus_dedup_tb,  ".aus_comp_id")
  intl_pf_long_tb <- harmonize_with_pf(intl_dedup_tb, ".intl_comp_id")
  excluded_aus_pf <- attr(aus_pf_long_tb, "excluded_pf_cats")

  # 3. Assign per-comparison Health Benefit and Cost direction codes
  apply_name_map <- function(paper_id_chr, raw_chr, role_1L) {
    if (is.null(name_map_tb) || nrow(name_map_tb) == 0L) return(raw_chr)
    sub_m <- dplyr::filter(name_map_tb, .data[["Role"]] == role_1L)
    if (nrow(sub_m) == 0L) return(raw_chr)
    keys <- paste(stringr::str_squish(sub_m[["Paper_id"]]), stringr::str_to_lower(stringr::str_squish(sub_m[["Raw_Name"]])), sep = "||")
    lk   <- stats::setNames(sub_m[["Display_Name"]], keys)
    qkey <- paste(stringr::str_squish(as.character(paper_id_chr)), stringr::str_to_lower(stringr::str_squish(raw_chr)), sep = "||")
    dplyr::coalesce(unname(lk[qkey]), raw_chr)
  }
  aus_pf_long_tb <- aus_pf_long_tb %>%
    dplyr::mutate(
      Intervention_Name_Raw = clean_chr(.data[["Final_Intervention"]]),
      Intervention_Name     = apply_name_map(.data[["Paper_id"]], .data[["Intervention_Name_Raw"]], "intervention"),
      Comparator_Raw        = dplyr::coalesce(
        dplyr::na_if(clean_chr(.data[["Final_Comparator"]]), ""),
        dplyr::na_if(clean_chr(.data[["Class_Comparator"]]), ""),
        "Not specified"
      ),
      Comparator_Clean      = apply_name_map(.data[["Paper_id"]], .data[["Comparator_Raw"]], "comparator"),
      Class_Severity_Code = fix_sev_typos(clean_chr(.data[["Class_Severity_Code"]])),
      Class_Disorder_Code = clean_chr(.data[["Class_Disorder_Code"]]),
      Class_Pop_Age_Code  = clean_chr(.data[["Class_Pop_Age_Code"]]),
      Class_Pop_Other_Code = clean_chr(.data[["Class_Pop_Other_Code"]]),
      .hb_dir = dplyr::case_when(
        !is.na(.data[["Outcome_CI_Lower"]]) & !is.na(.data[["Outcome_CI_Upper"]]) & .data[["Outcome_CI_Lower"]] > 0 ~ "Improved",
        !is.na(.data[["Outcome_CI_Lower"]]) & !is.na(.data[["Outcome_CI_Upper"]]) & .data[["Outcome_CI_Upper"]] < 0 ~ "Worse",
        !is.na(.data[["Outcome_CI_Lower"]]) & !is.na(.data[["Outcome_CI_Upper"]])                                   ~ "Uncertain",
        !is.na(.data[["Incremental_Outcome"]]) & .data[["Incremental_Outcome"]] > 0                                 ~ "Improved",
        !is.na(.data[["Incremental_Outcome"]]) & .data[["Incremental_Outcome"]] < 0                                 ~ "Worse",
        !is.na(.data[["Incremental_Outcome"]]) & .data[["Incremental_Outcome"]] == 0                                ~ "Uncertain",
        stringr::str_to_lower(clean_chr(.data[["Cost_Effectiveness_Status"]])) == "dominant"                        ~ "Improved",
        stringr::str_to_lower(clean_chr(.data[["Cost_Effectiveness_Status"]])) == "dominated"                       ~ "Worse",
        TRUE                                                                                                        ~ "Not reported"
      ),
      .cost_dir = dplyr::case_when(
        !is.na(.data[["Cost_CI_Lower"]]) & !is.na(.data[["Cost_CI_Upper"]]) & .data[["Cost_CI_Upper"]] < 0 ~ "Cost-saving",
        !is.na(.data[["Cost_CI_Lower"]]) & !is.na(.data[["Cost_CI_Upper"]]) & .data[["Cost_CI_Lower"]] > 0 ~ "Higher cost",
        !is.na(.data[["Cost_CI_Lower"]]) & !is.na(.data[["Cost_CI_Upper"]])                                ~ "Uncertain",
        !is.na(.data[["Incremental_Cost"]]) & .data[["Incremental_Cost"]] < 0                              ~ "Cost-saving",
        !is.na(.data[["Incremental_Cost"]]) & .data[["Incremental_Cost"]] > 0                              ~ "Higher cost",
        !is.na(.data[["Incremental_Cost"]]) & .data[["Incremental_Cost"]] == 0                             ~ "Uncertain",
        stringr::str_to_lower(clean_chr(.data[["Cost_Effectiveness_Status"]])) == "dominant"               ~ "Cost-saving",
        stringr::str_to_lower(clean_chr(.data[["Cost_Effectiveness_Status"]])) == "dominated"              ~ "Higher cost",
        TRUE                                                                                               ~ "Not reported"
      )
    )

  # 4. Determine primary catalogue placement per unique Intervention_Name
  if (isTRUE(repeat_multi_pf_pages_1L_lgl)) {
    pages_tb <- aus_pf_long_tb %>%
      dplyr::distinct(.data[["Parent_Order"]], .data[["PF_Parent_Category"]], .data[["PF_Category"]], .data[["Intervention_Name"]]) %>%
      dplyr::arrange(.data[["Parent_Order"]], .data[["PF_Category"]], stringr::str_to_lower(.data[["Intervention_Name"]]))
  } else {
    pages_tb <- aus_pf_long_tb %>%
      dplyr::arrange(.data[["Parent_Order"]], .data[["PF_Category"]], stringr::str_to_lower(.data[["Intervention_Name"]])) %>%
      dplyr::group_by(.data[["Intervention_Name"]]) %>%
      dplyr::slice(1L) %>%
      dplyr::ungroup() %>%
      dplyr::select("Parent_Order", "PF_Parent_Category", "PF_Category", "Intervention_Name") %>%
      dplyr::arrange(.data[["Parent_Order"]], .data[["PF_Category"]], stringr::str_to_lower(.data[["Intervention_Name"]]))
  }

  pages_tb <- pages_tb %>%
    dplyr::mutate(
      Page_Idx     = dplyr::row_number(),
      Bookmark_ID  = sprintf("vc_intv_%03d", .data[["Page_Idx"]]),
      Bkm_Num_Int  = 97000L + .data[["Page_Idx"]]
    )

  # 5. Build 3-way Index tables (all referencing Bookmark_ID)
  collapse_uniq <- function(x) {
    vals <- sort(unique(clean_chr(x)))
    vals <- vals[nzchar(vals) & !(stringr::str_to_upper(vals) %in% c("NA", "NO"))]
    if (length(vals) == 0L) "\u2014" else paste(vals, collapse = "; ")
  }

  intv_meta_tb <- aus_pf_long_tb %>%
    dplyr::group_by(.data[["Intervention_Name"]]) %>%
    dplyr::summarise(
      All_PF_Cats = collapse_uniq(.data[["PF_Category"]]),
      Disorders   = collapse_uniq(.data[["Class_Disorder_Code"]]),
      Severities  = collapse_uniq(.data[["Class_Severity_Code"]]),
      Age_Groups  = collapse_uniq(.data[["Class_Pop_Age_Code"]]),
      N_Studies   = dplyr::n_distinct(.data[["Paper_id"]]),
      .groups     = "drop"
    )

  idx_by_name_tb <- pages_tb %>%
    dplyr::left_join(intv_meta_tb, by = "Intervention_Name") %>%
    dplyr::arrange(stringr::str_to_lower(.data[["Intervention_Name"]])) %>%
    dplyr::transmute(
      Intervention   = .data[["Intervention_Name"]],
      PF_Category    = .data[["All_PF_Cats"]],
      Population     = paste0(.data[["Disorders"]], " | ", .data[["Severities"]], " | ", .data[["Age_Groups"]]),
      Page_Ref       = paste0("[[PAGEREF:", .data[["Bookmark_ID"]], "]]")
    )

  idx_by_pf_tb <- aus_pf_long_tb %>%
    dplyr::distinct(.data[["Parent_Order"]], .data[["PF_Parent_Category"]], .data[["PF_Category"]], .data[["Intervention_Name"]]) %>%
    dplyr::left_join(
      dplyr::select(pages_tb, "Intervention_Name", Primary_PF = "PF_Category", "Bookmark_ID"),
      by = "Intervention_Name"
    ) %>%
    dplyr::distinct(.data[["Parent_Order"]], .data[["PF_Parent_Category"]], .data[["PF_Category"]], .data[["Intervention_Name"]], .keep_all = TRUE) %>%
    dplyr::arrange(.data[["Parent_Order"]], .data[["PF_Category"]], stringr::str_to_lower(.data[["Intervention_Name"]])) %>%
    dplyr::transmute(
      Parent_Order       = .data[["Parent_Order"]],
      PF_Parent_Category = .data[["PF_Parent_Category"]],
      PF_Category        = .data[["PF_Category"]],
      Intervention       = dplyr::if_else(
        !isTRUE(repeat_multi_pf_pages_1L_lgl) & .data[["PF_Category"]] != .data[["Primary_PF"]],
        paste0(.data[["Intervention_Name"]], " (cross-listed)"),
        .data[["Intervention_Name"]]
      ),
      Page_Ref           = paste0("[[PAGEREF:", .data[["Bookmark_ID"]], "]]")
    )

  build_pop_index <- function(col_1L, group_lbl_1L) {
    aus_pf_long_tb %>%
      dplyr::distinct(.data[["Intervention_Name"]], .val = .data[[col_1L]]) %>%
      tidyr::separate_rows(".val", sep = "\\s*[;|,]\\s*") %>%
      dplyr::mutate(.val = clean_chr(.data[[".val"]])) %>%
      dplyr::filter(nzchar(.data[[".val"]]), !(stringr::str_to_upper(.data[[".val"]]) %in% c("NA", "NO"))) %>%
      dplyr::distinct(.data[[".val"]], .data[["Intervention_Name"]]) %>%
      dplyr::left_join(dplyr::distinct(pages_tb, .data[["Intervention_Name"]], .keep_all = TRUE), by = "Intervention_Name") %>%
      dplyr::arrange(stringr::str_to_lower(.data[[".val"]]), stringr::str_to_lower(.data[["Intervention_Name"]])) %>%
      dplyr::transmute(
        Pop_Domain   = group_lbl_1L,
        Pop_Group    = .data[[".val"]],
        Intervention = .data[["Intervention_Name"]],
        PF_Category  = .data[["PF_Category"]],
        Page_Ref     = paste0("[[PAGEREF:", .data[["Bookmark_ID"]], "]]")
      )
  }

  idx_by_pop_tb <- dplyr::bind_rows(
    build_pop_index("Class_Disorder_Code", "Disorder"),
    build_pop_index("Class_Severity_Code", "Severity"),
    build_pop_index("Class_Pop_Age_Code",  "Age Group")
  )
  vc_cb_ls <- if (!is.null(nc_xlsx_1L) && file.exists(nc_xlsx_1L)) {
    make_vc_filtered_codebook_ls(aus_pf_long_tb, read_vc_codebook_tb(nc_xlsx_1L))
  } else {
    list(filtered_cb_tb = tibble::tibble(), unmatched_tb = tibble::tibble())
  }
  conflicts_dropped_tb <- dplyr::bind_rows(aus_dropped_tb, intl_dropped_tb)
  # 6. Audit summary for console verification
  audit_ls <- list(
    aus_hq_start_n          = nrow(aus_hq_tb),
    aus_dedup_n             = nrow(aus_dedup_tb),
    aus_dedup_papers_n      = dplyr::n_distinct(aus_dedup_tb[["Paper_id"]]),
    aus_included_comps_n    = dplyr::n_distinct(aus_pf_long_tb[[".aus_comp_id"]]),
    aus_included_papers_n   = dplyr::n_distinct(aus_pf_long_tb[["Paper_id"]]),
    aus_included_pages_n    = nrow(pages_tb),
    aus_excluded_pf_cats    = excluded_aus_pf,
    intl_hq_start_n         = nrow(itl_hq_tb),
    intl_dedup_n            = nrow(intl_dedup_tb),
    intl_dedup_papers_n     = dplyr::n_distinct(intl_dedup_tb[["Paper_id"]]),
    eff_long_rows_n         = nrow(eff_long_tb),
    aus_conflicts_dropped_n = nrow(aus_dropped_tb),
    intl_conflicts_dropped_n = nrow(intl_dropped_tb)
  )

  list(
    pages_tb             = pages_tb,
    aus_pf_long_tb       = aus_pf_long_tb,
    intl_pf_long_tb      = intl_pf_long_tb,
    eff_long_tb          = eff_long_tb,
    codebook_tb          = codebook_tb,
    filtered_cb_tb       = vc_cb_ls[["filtered_cb_tb"]],
    unmatched_cb_tb      = vc_cb_ls[["unmatched_tb"]],
    conflicts_dropped_tb = conflicts_dropped_tb,
    idx_by_name_tb       = idx_by_name_tb,
    idx_by_pf_tb         = idx_by_pf_tb,
    idx_by_pop_tb        = idx_by_pop_tb,
    audit_ls             = audit_ls
  )
}


#' Table 2: Value in Mind Assessment Scorecard Flextable + Comparator Footnotes
#' @export
make_vc_assessment_ls <- function(
    intv_tb,
    font_1L           = "Arial Narrow",
    font_size_dbl     = 7.5,
    header_bg_1L      = "#00384E",
    target_width_dbl  = 7.07,
    nya_label_1L      = "Not yet assessed (NYA)",
    higher_cost_bg_1L = "#FEE2E2",
    higher_cost_fg_1L = "#991B1B"
) {
  u_tb <- intv_tb %>%
    dplyr::distinct(.data[[".aus_comp_id"]], .keep_all = TRUE) %>%
    dplyr::arrange(.data[["Author_Year"]], .data[["Comparator_Clean"]])

  n_comp <- nrow(u_tb)
  n_stud <- dplyr::n_distinct(u_tb[["Paper_id"]])
  fn_keys <- if (n_comp <= 26L) letters[seq_len(n_comp)] else as.character(seq_len(n_comp))
  fn_tag  <- paste0("[", paste(fn_keys, collapse = ","), "]")

  summarize_domain <- function(vals_chr, pos_1L, neg_1L, pos_lbl, neg_lbl, neg_bg = "#FEE2E2", neg_fg = "#991B1B") {
    n_pos <- sum(vals_chr == pos_1L)
    n_neg <- sum(vals_chr == neg_1L)
    n_unc <- sum(vals_chr %in% c("Uncertain", "Marginal"))
    n_nr  <- sum(vals_chr == "Not reported")

    if (n_nr == length(vals_chr)) {
      return(list(
        txt = sprintf("Not separately reported\n(%d %s, %d comp.) %s",
                      n_stud, ifelse(n_stud == 1L, "study", "studies"), n_comp, fn_tag),
        bg = "#F1F5F9", fg = "#475569"
      ))
    }

    if (n_pos > 0L && n_neg == 0L && n_unc == 0L) {
      hdr <- pos_lbl; bg <- "#D1FAE5"; fg <- "#065F46"
    } else if (n_neg > 0L && n_pos == 0L && n_unc == 0L) {
      hdr <- neg_lbl; bg <- neg_bg; fg <- neg_fg
    } else if (n_pos > 0L && n_neg > 0L) {
      hdr <- "Mixed"; bg <- "#E0E7FF"; fg <- "#3730A3"
    } else {
      hdr <- "Uncertain"; bg <- "#FEF3C7"; fg <- "#92400E"
    }

    bits <- c(
      if (n_pos > 0L) sprintf("%d %s", n_pos, pos_lbl),
      if (n_neg > 0L) sprintf("%d %s", n_neg, neg_lbl),
      if (n_unc > 0L) sprintf("%d Uncertain/Marginal", n_unc),
      if (n_nr  > 0L) sprintf("%d NR", n_nr)
    )
    txt <- sprintf(
      "%s\n%d %s (%d %s)\n%s %s",
      hdr,
      n_stud, ifelse(n_stud == 1L, "study", "studies"),
      n_comp, ifelse(n_comp == 1L, "comp.", "comps."),
      paste(bits, collapse = "; "),
      fn_tag
    )
    list(txt = txt, bg = bg, fg = fg)
  }

  hb_res <- summarize_domain(u_tb[[".hb_dir"]],    "Improved",       "Worse",              "Improved",       "Worse")
  co_res <- summarize_domain(u_tb[[".cost_dir"]],  "Cost-saving",    "Higher cost",        "Cost-saving",    "Higher cost",
                             neg_bg = higher_cost_bg_1L, neg_fg = higher_cost_fg_1L)
  ce_res <- summarize_domain(u_tb[[".ce_bucket"]], "Cost-effective", "Not cost-effective", "Cost-effective", "Not cost-effective")

  disp_tb <- tibble::tibble(
    `Health benefit`         = hb_res[["txt"]],
    `Cost`                   = co_res[["txt"]],
    `Cost-effectiveness`     = ce_res[["txt"]],
    `Acceptability`          = nya_label_1L,
    `Access to care`         = nya_label_1L,
    `Benefits beyond health` = nya_label_1L
  )

  bdr_thin <- officer::fp_border(color = "#CBD5E1", width = 0.5)
  bdr_hdr  <- officer::fp_border(color = header_bg_1L, width = 0.75)
  col_w    <- rep(round(target_width_dbl / 6, 3), 6L)

  ft <- flextable::flextable(disp_tb) %>%
    flextable::font(fontname = font_1L, part = "all") %>%
    flextable::fontsize(size = font_size_dbl, part = "body") %>%
    flextable::fontsize(size = font_size_dbl + 0.5, part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::bold(i = 1L, j = 1L:3L, part = "body") %>%
    flextable::color(color = "#FFFFFF", part = "header") %>%
    flextable::bg(bg = header_bg_1L, part = "header") %>%
    flextable::bg(i = 1L, j = 1L, bg = hb_res[["bg"]], part = "body") %>%
    flextable::color(i = 1L, j = 1L, color = hb_res[["fg"]], part = "body") %>%
    flextable::bg(i = 1L, j = 2L, bg = co_res[["bg"]], part = "body") %>%
    flextable::color(i = 1L, j = 2L, color = co_res[["fg"]], part = "body") %>%
    flextable::bg(i = 1L, j = 3L, bg = ce_res[["bg"]], part = "body") %>%
    flextable::color(i = 1L, j = 3L, color = ce_res[["fg"]], part = "body") %>%
    flextable::bg(i = 1L, j = 4L:6L, bg = "#E2E8F0", part = "body") %>%
    flextable::color(i = 1L, j = 4L:6L, color = "#475569", part = "body") %>%
    flextable::border_remove() %>%
    flextable::hline(border = bdr_thin, part = "body") %>%
    flextable::vline(border = bdr_thin, part = "body") %>%
    flextable::hline_top(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "body") %>%
    flextable::padding(padding.top = 3, padding.bottom = 3, padding.left = 3, padding.right = 3, part = "all") %>%
    flextable::valign(valign = "center", part = "all") %>%
    flextable::align(align = "center", part = "all") %>%
    flextable::width(width = col_w) %>%
    flextable::set_table_properties(layout = "fixed", opts_word = list(split = FALSE, repeat_headers = TRUE))

  # Comparator footnotes tied to [a], [b], ...
  fn_lines_chr <- vapply(seq_len(n_comp), function(k) {
    out_lbl <- if (nzchar(u_tb[[".outcome_norm"]][k])) paste0("/", u_tb[[".outcome_norm"]][k]) else ""
    sprintf(
      "[%s] %s (%s; %s%s) vs. %s \u2014 Health: %s; Cost: %s; CE: %s.",
      fn_keys[k],
      u_tb[["Author_Year"]][k],
      u_tb[[".persp_clean"]][k],
      u_tb[[".ee_type"]][k],
      out_lbl,
      u_tb[["Comparator_Clean"]][k],
      u_tb[[".hb_dir"]][k],
      u_tb[[".cost_dir"]][k],
      u_tb[[".ce_bucket"]][k]
    )
  }, character(1L))

  list(ft = ft, footnotes_chr = fn_lines_chr)
}

#' Table 3: Context - Other Assessments (One Row per PF Category & Intervention Type Name)
#' @export
make_vc_context_ft <- function(
    intv_tb,
    intl_pf_long_tb,
    eff_long_tb,
    codebook_tb      = NULL,
    font_1L          = "Arial Narrow",
    font_size_dbl    = 7.5,
    header_bg_1L     = "#00384E",
    target_width_dbl = 7.07
) {
  norm_dashes <- function(x) {
    stringr::str_replace_all(x, "[\u2010\u2011\u2012\u2013\u2014\u2015\u2212]", "-")
  }

  has_spt_tok <- function(col_chr, tok_1L) {
    esc <- stringr::str_replace_all(tok_1L, "([.^$|()*+?{}\\[\\]\\\\-])", "\\\\\\1")
    pat <- paste0("(?<![A-Za-z0-9-])", esc, "(?![A-Za-z0-9+-])")
    txt <- norm_dashes(stringr::str_squish(dplyr::coalesce(as.character(col_chr), "")))
    grepl(pat, txt, perl = TRUE, ignore.case = TRUE)
  }

  fmt_intl <- function(df) {
    df_u <- dplyr::distinct(df, .data[[".intl_comp_id"]], .keep_all = TRUE)
    if (nrow(df_u) == 0L) return("No international HQ CE comparisons")
    n_st <- dplyr::n_distinct(df_u[["Paper_id"]])
    n_co <- nrow(df_u)
    n_ce <- sum(df_u[[".ce_bucket"]] == "Cost-effective")
    n_no <- sum(df_u[[".ce_bucket"]] == "Not cost-effective")
    n_un <- sum(df_u[[".ce_bucket"]] %in% c("Uncertain", "Marginal"))
    sprintf("%d %s (%d %s): %d CE, %d Not CE, %d Uncertain/Marginal",
            n_st, ifelse(n_st == 1L, "study", "studies"),
            n_co, ifelse(n_co == 1L, "comp.", "comps."),
            n_ce, n_no, n_un)
  }

  fmt_eff <- function(df) {
    df_u <- dplyr::distinct(df, .data[[".eff_row_id"]], .keep_all = TRUE)
    if (nrow(df_u) == 0L) return("No clinical effectiveness records")
    n_y <- sum(df_u[["Effective"]] == "Yes", na.rm = TRUE)
    n_n <- sum(df_u[["Effective"]] == "No", na.rm = TRUE)
    n_u <- sum(grepl("uncertain", df_u[["Effective"]], ignore.case = TRUE), na.rm = TRUE)
    sprintf("%d %s: %d Yes, %d No, %d Uncertain",
            nrow(df_u), ifelse(nrow(df_u) == 1L, "record", "records"), n_y, n_n, n_u)
  }

  pf_cats_chr <- sort(unique(stringr::str_squish(dplyr::coalesce(as.character(intv_tb[["PF_Category"]]), ""))))
  pf_cats_chr <- pf_cats_chr[nzchar(pf_cats_chr)]

  # Extract raw intervention-type tokens, excluding uninformative placeholders
  spt_raw_chr  <- norm_dashes(stringr::str_squish(dplyr::coalesce(as.character(intv_tb[["Class_SPT_Code"]]), "")))
  spt_toks_chr <- unlist(stringr::str_split(spt_raw_chr, "\\s*[,;|]\\s*"))
  spt_toks_chr <- stringr::str_squish(stringr::str_replace(spt_toks_chr, "(?i)^mixed\\s*:\\s*", ""))
  spt_chr <- sort(unique(spt_toks_chr[
    nzchar(spt_toks_chr) & !(stringr::str_to_upper(spt_toks_chr) %in% c("NA", "NS", "NO", "MIXED"))
  ]))

  # Resolve each token to its full category name and collapse tokens sharing the same label
  spt_lbl_chr <- vapply(spt_chr, function(tk_1L) {
    get_vc_text_from_codes(
      vals_chr           = tk_1L,
      domain_1L          = "Intervention Type",
      codebook_tb        = codebook_tb,
      labels_only_1L_lgl = TRUE
    )
  }, character(1L))
  grp_lbls_chr <- sort(unique(spt_lbl_chr[nzchar(spt_lbl_chr) & spt_lbl_chr != "\u2014"]))

  disp_ls    <- list()
  banner_idx <- integer(0)
  cur_r      <- 0L

  add_banner <- function(title_1L) {
    cur_r      <<- cur_r + 1L
    banner_idx <<- c(banner_idx, cur_r)
    disp_ls[[length(disp_ls) + 1L]] <<- tibble::tibble(
      `PF Category / Intervention Type` = title_1L,
      `International HQ CE Evidence`    = title_1L,
      `Clinical Effectiveness Evidence` = title_1L
    )
  }

  # 1. One row per Planning Framework category
  add_banner("Planning Framework category")
  for (pf_1L in pf_cats_chr) {
    intl_one_pf <- dplyr::filter(intl_pf_long_tb, .data[["PF_Category"]] == pf_1L)
    eff_one_pf  <- dplyr::filter(eff_long_tb,     .data[["PF_Category"]] == pf_1L)
    cur_r <- cur_r + 1L
    disp_ls[[length(disp_ls) + 1L]] <- tibble::tibble(
      `PF Category / Intervention Type` = pf_1L,
      `International HQ CE Evidence`    = fmt_intl(intl_one_pf),
      `Clinical Effectiveness Evidence` = fmt_eff(eff_one_pf)
    )
  }

  # 2. One row per resolved intervention-type category name (within mapped PF categories)
  if (length(grp_lbls_chr) > 0L) {
    intl_pf_sub <- dplyr::filter(intl_pf_long_tb, .data[["PF_Category"]] %in% pf_cats_chr)
    eff_pf_sub  <- dplyr::filter(eff_long_tb,     .data[["PF_Category"]] %in% pf_cats_chr)

    add_banner("Intervention type (within mapped PF categories)")
    for (lbl_1L in grp_lbls_chr) {
      toks_for_lbl <- spt_chr[spt_lbl_chr == lbl_1L]
      intl_hit     <- Reduce(`|`, lapply(toks_for_lbl, function(t) has_spt_tok(intl_pf_sub[["Class_SPT_Code"]], t)))
      eff_hit      <- Reduce(`|`, lapply(toks_for_lbl, function(t) has_spt_tok(eff_pf_sub[["SPT_Code"]],        t)))
      intl_one_spt <- intl_pf_sub[intl_hit, , drop = FALSE]
      eff_one_spt  <- eff_pf_sub[eff_hit,  , drop = FALSE]

      cur_r <- cur_r + 1L
      disp_ls[[length(disp_ls) + 1L]] <- tibble::tibble(
        `PF Category / Intervention Type` = lbl_1L,
        `International HQ CE Evidence`    = fmt_intl(intl_one_spt),
        `Clinical Effectiveness Evidence` = fmt_eff(eff_one_spt)
      )
    }
  }

  disp_tb  <- dplyr::bind_rows(disp_ls)
  bdr_thin <- officer::fp_border(color = "#CBD5E1", width = 0.5)
  bdr_hdr  <- officer::fp_border(color = header_bg_1L, width = 0.75)

  ft <- flextable::flextable(disp_tb) %>%
    flextable::font(fontname = font_1L, part = "all") %>%
    flextable::fontsize(size = font_size_dbl, part = "body") %>%
    flextable::fontsize(size = font_size_dbl + 0.5, part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::bold(j = 1L, part = "body") %>%
    flextable::color(color = "#FFFFFF", part = "header") %>%
    flextable::bg(bg = header_bg_1L, part = "header") %>%
    flextable::border_remove() %>%
    flextable::hline(border = bdr_thin, part = "body") %>%
    flextable::vline(border = bdr_thin, part = "body") %>%
    flextable::hline_top(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "body") %>%
    flextable::padding(padding.top = 2.5, padding.bottom = 2.5, padding.left = 4, padding.right = 4, part = "all") %>%
    flextable::valign(valign = "top", part = "body") %>%
    flextable::align(align = "left", part = "all") %>%
    flextable::width(width = round(target_width_dbl * c(0.32, 0.34, 0.34), 2)) %>%
    flextable::set_table_properties(
      layout    = "fixed",
      opts_word = list(split = FALSE, repeat_headers = TRUE)
    )

  for (ri in banner_idx) {
    ft <- flextable::merge_at(ft, i = ri, j = 1L:3L, part = "body")
  }

  ft <- ft %>%
    flextable::bg(i = banner_idx, bg = "#E6EEF2", part = "body") %>%
    flextable::color(i = banner_idx, color = header_bg_1L, part = "body") %>%
    flextable::bold(i = banner_idx, part = "body") %>%
    flextable::keep_with_next(i = banner_idx, value = TRUE, part = "body")

  attr(ft, "has_spt_rows") <- length(grp_lbls_chr) > 0L
  ft
}

#' Chapter 1 Document-Filtered Codebook Flextable
#' @export
make_vc_codebook_ft <- function(
    filtered_cb_tb,
    font_1L          = "Arial Narrow",
    font_size_dbl    = 7.5,
    header_bg_1L     = "#00384E",
    target_width_dbl = 7.07
) {
  disp_ls    <- list()
  banner_idx <- integer(0)
  cur_r      <- 0L

  for (g in unique(filtered_cb_tb[["Code_Group"]])) {
    sub_g      <- dplyr::filter(filtered_cb_tb, .data[["Code_Group"]] == g)
    cur_r      <- cur_r + 1L
    banner_idx <- c(banner_idx, cur_r)
    disp_ls[[length(disp_ls) + 1L]] <- tibble::tibble(Code = g, `Definition / Label` = g)
    disp_ls[[length(disp_ls) + 1L]] <- tibble::tibble(Code = sub_g[["Code"]], `Definition / Label` = sub_g[["Label"]])
    cur_r <- cur_r + nrow(sub_g)
  }
  disp_tb  <- dplyr::bind_rows(disp_ls)
  bdr_thin <- officer::fp_border(color = "#CBD5E1", width = 0.5)
  bdr_hdr  <- officer::fp_border(color = header_bg_1L, width = 0.75)

  ft <- flextable::flextable(disp_tb) %>%
    flextable::font(fontname = font_1L, part = "all") %>%
    flextable::fontsize(size = font_size_dbl, part = "body") %>%
    flextable::fontsize(size = font_size_dbl + 0.5, part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::color(color = "#FFFFFF", part = "header") %>%
    flextable::bg(bg = header_bg_1L, part = "header") %>%
    flextable::border_remove() %>%
    flextable::hline(border = bdr_thin, part = "body") %>%
    flextable::hline_top(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "body") %>%
    flextable::padding(padding.top = 2, padding.bottom = 2, padding.left = 4, padding.right = 4, part = "body") %>%
    flextable::padding(padding.top = 3, padding.bottom = 3, padding.left = 4, padding.right = 4, part = "header") %>%
    flextable::valign(valign = "top", part = "body") %>%
    flextable::align(align = "left", part = "all") %>%
    flextable::width(j = 1L, width = round(target_width_dbl * 0.25, 2)) %>%
    flextable::width(j = 2L, width = round(target_width_dbl * 0.75, 2)) %>%
    flextable::set_table_properties(layout = "fixed", opts_word = list(split = FALSE, repeat_headers = TRUE))

  for (ri in banner_idx) ft <- flextable::merge_at(ft, i = ri, j = 1L:2L, part = "body")
  ft %>%
    flextable::bg(i = banner_idx, bg = "#E6EEF2", part = "body") %>%
    flextable::color(i = banner_idx, color = header_bg_1L, part = "body") %>%
    flextable::bold(i = banner_idx, part = "body") %>%
    flextable::keep_with_next(i = banner_idx, value = TRUE, part = "body")
}

#' Table 1: Intervention Description Profile Flextable
#' @export
make_vc_description_ft <- function(
    intv_tb,
    codebook_tb      = NULL,
    font_1L          = "Arial Narrow",
    font_size_dbl    = 8,
    header_bg_1L     = "#00384E",
    target_width_dbl = 7.07
) {
  clean_str <- function(x) {
    stringr::str_squish(gsub("[\r\n]+", " ", dplyr::coalesce(as.character(x), "")))
  }

  uniq_join <- function(col_1L) {
    if (!(col_1L %in% names(intv_tb))) return("\u2014")
    v <- clean_str(intv_tb[[col_1L]])
    v <- unique(v[nzchar(v) & !(stringr::str_to_upper(v) %in% c("NA", "NO"))])
    if (length(v) == 0L) "\u2014" else paste(v, collapse = "; ")
  }

  u_tb      <- dplyr::distinct(intv_tb, .data[[".aus_comp_id"]], .keep_all = TRUE)
  pf_all_1L <- paste(sort(unique(intv_tb[["PF_Category"]])), collapse = "; ")

  # Row 1: append (Source label: ...) only when name mapping altered the raw label
  intv_lbl  <- uniq_join("Intervention_Name")
  desc_code <- uniq_join("Intervention_Description_Code")

  raw_diffs_chr <- if ("Intervention_Name_Raw" %in% names(u_tb)) {
    cur_nm <- clean_str(u_tb[["Intervention_Name"]])
    raw_nm <- clean_str(u_tb[["Intervention_Name_Raw"]])
    unique(raw_nm[nzchar(raw_nm) & raw_nm != cur_nm])
  } else {
    character(0)
  }

  intv_display_1L <- if (length(raw_diffs_chr) > 0L && intv_lbl != "\u2014") {
    paste0(intv_lbl, " (Source label: ", paste(raw_diffs_chr, collapse = "; "), ")")
  } else {
    intv_lbl
  }

  row1_details_1L <- paste(
    Filter(function(x) x != "\u2014", c(intv_display_1L, desc_code)),
    collapse = " \u2014 "
  )
  if (!nzchar(row1_details_1L)) row1_details_1L <- "\u2014"

  pop_detail_1L <- paste(
    Filter(function(x) x != "\u2014", c(
      uniq_join("Class_Population"),
      uniq_join("Population_Extract")
    )),
    collapse = " | "
  )
  if (!nzchar(pop_detail_1L)) pop_detail_1L <- "\u2014"

  disp_tb <- tibble::tibble(
    Field   = c(
      "Intervention & short code",
      "Planning Framework category",
      "Intervention category",
      "Target disorder & diagnosis",
      "Severity & age group",
      "Population details & other descriptors",
      "Delivered by",
      "Delivery modality & arrangement",
      "Setting / context",
      "Study source(s)"
    ),
    Details = c(
      row1_details_1L,
      pf_all_1L,
      get_vc_text_from_codes(
        vals_chr           = u_tb[["Class_SPT_Code"]],
        domain_1L          = "Intervention Type",
        codebook_tb        = codebook_tb,
        labels_only_1L_lgl = TRUE
      ),
      paste(Filter(function(x) x != "\u2014", c(
        get_vc_text_from_codes(u_tb[["Class_Disorder_Code"]], "Disorder", codebook_tb),
        uniq_join("Diagnosis")
      )), collapse = " | "),
      paste0(
        "Severity: ", uniq_join("Class_Severity_Code"),
        " | Age: ", get_vc_text_from_codes(u_tb[["Class_Pop_Age_Code"]], "Population", codebook_tb)
      ),
      paste0(
        pop_detail_1L,
        if (uniq_join("Class_Pop_Other_Code") != "\u2014") {
          paste0(" (Other: ", uniq_join("Class_Pop_Other_Code"), ")")
        } else {
          ""
        }
      ),
      uniq_join("Class_Deliverer"),
      paste0(
        "Modality (Format A): ", uniq_join("Class_Format_A"),
        " | Arrangement (Format B): ", uniq_join("Class_Format_B")
      ),
      uniq_join("Setting_Category"),
      paste(
        unique(sprintf("%s (%s; %s)", u_tb[["Author_Year"]], u_tb[[".persp_clean"]], u_tb[[".ee_type"]])),
        collapse = "; "
      )
    )
  )

  bdr_thin <- officer::fp_border(color = "#CBD5E1", width = 0.5)
  bdr_hdr  <- officer::fp_border(color = header_bg_1L, width = 0.75)

  flextable::flextable(disp_tb) %>%
    flextable::font(fontname = font_1L, part = "all") %>%
    flextable::fontsize(size = font_size_dbl, part = "body") %>%
    flextable::fontsize(size = font_size_dbl + 0.5, part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::bold(j = 1L, part = "body") %>%
    flextable::color(color = "#FFFFFF", part = "header") %>%
    flextable::bg(bg = header_bg_1L, part = "header") %>%
    flextable::bg(j = 1L, bg = "#F8FAFC", part = "body") %>%
    flextable::border_remove() %>%
    flextable::hline(border = bdr_thin, part = "body") %>%
    flextable::vline(border = bdr_thin, part = "body") %>%
    flextable::hline_top(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "body") %>%
    flextable::padding(padding.top = 2, padding.bottom = 2, padding.left = 4, padding.right = 4, part = "body") %>%
    flextable::padding(padding.top = 3, padding.bottom = 3, padding.left = 4, padding.right = 4, part = "header") %>%
    flextable::valign(valign = "top", part = "body") %>%
    flextable::align(align = "left", part = "all") %>%
    flextable::width(j = 1L, width = round(target_width_dbl * 0.27, 2)) %>%
    flextable::width(j = 2L, width = round(target_width_dbl * 0.73, 2)) %>%
    flextable::set_table_properties(
      layout    = "fixed",
      opts_word = list(split = FALSE, repeat_headers = TRUE)
    )
}

#' Filter the Full Codebook Strictly to Codes Used in the Rendered Value Catalogue
#' @export
make_vc_filtered_codebook_ls <- function(aus_pf_long_tb, vc_full_cb_tb) {
  u_tb <- dplyr::distinct(aus_pf_long_tb, .data[[".aus_comp_id"]], .keep_all = TRUE)

  norm_dashes <- function(x) {
    stringr::str_replace_all(x, "[\u2010\u2011\u2012\u2013\u2014\u2015\u2212]", "-")
  }

  tokenize_col <- function(vals_chr) {
    raw_chr <- norm_dashes(stringr::str_squish(gsub("[\r\n]+", " ", dplyr::coalesce(as.character(vals_chr), ""))))
    raw_chr <- raw_chr[nzchar(raw_chr)]
    if (length(raw_chr) == 0L) return(character(0))

    has_assumed <- any(grepl("assumed", raw_chr, ignore.case = TRUE))
    toks <- unlist(stringr::str_split(raw_chr, "\\s*[,;|/]\\s*"))
    toks <- stringr::str_squish(toks)

    has_mixed <- any(grepl("(?i)^mixed\\b", toks))
    toks <- stringr::str_replace(toks, "(?i)^mixed\\s*:\\s*", "")
    toks <- stringr::str_replace_all(toks, "(?i)\\(\\s*assumed\\s*\\)", "")
    toks <- stringr::str_replace_all(toks, c("\\bSYPMTOMS\\b" = "SYMPTOMS", "\\bDIAGOSED\\b" = "DIAGNOSED"))
    toks <- stringr::str_squish(gsub("\\s*\\([^)]*\\)\\s*", " ", toks))
    toks <- toks[nzchar(toks)]

    if (has_mixed)   toks <- c(toks, "MIXED")
    if (has_assumed) toks <- c(toks, "ASSUMED")

    unique(toks)
  }

  col_map_ls <- list(
    "Disorder codes"                             = "Class_Disorder_Code",
    "Severity codes"                             = "Class_Severity_Code",
    "Population age codes"                       = "Class_Pop_Age_Code",
    "Population other codes"                     = "Class_Pop_Other_Code",
    "SPT codes"                                  = "Class_SPT_Code",
    "Format A \u2013 Delivery Modality codes"    = "Class_Format_A",
    "Format B \u2013 Delivery Arrangement codes" = "Class_Format_B"
  )

  kept_ls   <- list()
  missed_ls <- list()

  for (grp_1L in names(col_map_ls)) {
    col_1L <- col_map_ls[[grp_1L]]
    if (!(col_1L %in% names(u_tb))) next
    toks_chr <- tokenize_col(u_tb[[col_1L]])
    toks_chr <- toks_chr[!(stringr::str_to_upper(toks_chr) %in% c("NA", "NO", ""))]
    if (length(toks_chr) == 0L) next

    cb_grp <- dplyr::filter(vc_full_cb_tb, .data[["Code_Group"]] == grp_1L)
    cb_keys <- norm_dashes(stringr::str_to_upper(stringr::str_squish(cb_grp[["Code"]])))

    # Match exact token first; fall back to stripping trailing "+" (e.g. CBT+ -> CBT)
    match_keys <- unique(vapply(toks_chr, function(tk) {
      uk <- stringr::str_to_upper(tk)
      if (uk %in% cb_keys) {
        uk
      } else {
        uk_base <- sub("\\+$", "", uk)
        if (uk_base %in% cb_keys) uk_base else uk
      }
    }, character(1L)))

    matched_tb <- cb_grp %>%
      dplyr::filter(stringr::str_to_upper(stringr::str_squish(.data[["Code"]])) %in% match_keys) %>%
      dplyr::distinct(.data[["Code_Group"]], .data[["Code"]], .data[["Label"]]) %>%
      dplyr::arrange(stringr::str_to_lower(.data[["Code"]]))

    if (nrow(matched_tb) > 0L) kept_ls[[grp_1L]] <- matched_tb

    unmatched_chr <- sort(setdiff(match_keys, cb_keys))
    if (length(unmatched_chr) > 0L) {
      missed_ls[[grp_1L]] <- tibble::tibble(Code_Group = grp_1L, Unmatched_Token = unmatched_chr)
    }
  }

  # Add compact shorthand codes used inside Value in Mind tables
  abbr_tb <- tibble::tibble(
    Code_Group = "Assessment & table shorthand",
    Code       = c("CE", "Not CE", "NR", "NYA", "CUA", "CBA", "ROI", "QALY", "DALY"),
    Label      = c(
      "Cost-effective",
      "Not cost-effective",
      "Not separately reported",
      "Not yet assessed (placeholder criterion)",
      "Cost-utility analysis",
      "Cost-benefit analysis",
      "Return on investment",
      "Quality-adjusted life year",
      "Disability-adjusted life year (averted)"
    )
  )

  list(
    filtered_cb_tb = dplyr::bind_rows(dplyr::bind_rows(kept_ls), abbr_tb),
    unmatched_tb   = dplyr::bind_rows(missed_ls)
  )
}

#' Generic Styled Index Flextable Builder
#' @export
make_vc_index_ft <- function(
    df,
    col_widths_dbl,
    font_1L      = "Arial Narrow",
    font_size_dbl = 7.5,
    header_bg_1L = "#00384E"
) {
  bdr_thin <- officer::fp_border(color = "#CBD5E1", width = 0.5)
  bdr_hdr  <- officer::fp_border(color = header_bg_1L, width = 0.75)

  flextable::flextable(df) %>%
    flextable::font(fontname = font_1L, part = "all") %>%
    flextable::fontsize(size = font_size_dbl, part = "body") %>%
    flextable::fontsize(size = font_size_dbl + 0.5, part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::color(color = "#FFFFFF", part = "header") %>%
    flextable::bg(bg = header_bg_1L, part = "header") %>%
    flextable::border_remove() %>%
    flextable::hline(border = bdr_thin, part = "body") %>%
    flextable::hline_top(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "body") %>%
    flextable::padding(padding.top = 2, padding.bottom = 2, padding.left = 3.5, padding.right = 3.5, part = "body") %>%
    flextable::padding(padding.top = 3, padding.bottom = 3, padding.left = 3.5, padding.right = 3.5, part = "header") %>%
    flextable::valign(valign = "top", part = "body") %>%
    flextable::align(align = "left", part = "all") %>%
    flextable::align(j = ncol(df), align = "right", part = "all") %>%
    flextable::width(width = col_widths_dbl) %>%
    flextable::set_table_properties(layout = "fixed", opts_word = list(split = FALSE, repeat_headers = TRUE))
}

#' Chapter 1 Colour-Coding Legend Flextable (Matches Table 2 Scorecard Palette)
#' @export
make_vc_legend_ft <- function(
    font_1L           = "Arial Narrow",
    font_size_dbl     = 8,
    header_bg_1L      = "#00384E",
    target_width_dbl  = 7.07,
    higher_cost_bg_1L = "#FEE2E2",
    higher_cost_fg_1L = "#991B1B"
) {
  leg_tb <- tibble::tibble(
    Rating = c(
      "Favourable",
      "Unfavourable / Higher cost",
      "Uncertain / Marginal",
      "Mixed findings",
      "Not separately reported (NR)",
      "Not yet assessed (NYA)"
    ),
    `Health benefit` = c(
      "Improved (point estimate positive; CI/UI excludes 0 when reported)",
      "Worse (point estimate negative; CI/UI excludes 0 when reported)",
      "CI/UI crosses 0 or point estimate = 0",
      "Both improved and worse comparisons",
      "Incremental outcome not separately reported",
      "\u2014"
    ),
    Cost = c(
      "Cost-saving (point estimate negative; CI/UI excludes 0 when reported)",
      "Higher cost (point estimate positive; CI/UI excludes 0 when reported)",
      "CI/UI crosses 0 or point estimate = 0",
      "Both cost-saving and higher-cost comparisons",
      "Incremental cost not separately reported",
      "\u2014"
    ),
    `Cost-effectiveness` = c(
      "Cost-effective / Dominant",
      "Not cost-effective / Dominated",
      "Uncertain or Marginal",
      "Both CE and Not CE comparisons",
      "\u2014",
      "\u2014"
    ),
    `Placeholder criteria` = c(
      "\u2014", "\u2014", "\u2014", "\u2014", "\u2014",
      "Acceptability, Access to care, Benefits beyond health"
    )
  )

  bdr_thin <- officer::fp_border(color = "#CBD5E1", width = 0.5)
  bdr_hdr  <- officer::fp_border(color = header_bg_1L, width = 0.75)

  flextable::flextable(leg_tb) %>%
    flextable::font(fontname = font_1L, part = "all") %>%
    flextable::fontsize(size = font_size_dbl, part = "body") %>%
    flextable::fontsize(size = font_size_dbl + 0.5, part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::bold(j = 1L, part = "body") %>%
    flextable::color(color = "#FFFFFF", part = "header") %>%
    flextable::bg(bg = header_bg_1L, part = "header") %>%
    flextable::bg(i = 1L, j = 1L, bg = "#D1FAE5", part = "body") %>%
    flextable::color(i = 1L, j = 1L, color = "#065F46", part = "body") %>%
    flextable::bg(i = 2L, j = 1L, bg = higher_cost_bg_1L, part = "body") %>%
    flextable::color(i = 2L, j = 1L, color = higher_cost_fg_1L, part = "body") %>%
    flextable::bg(i = 3L, j = 1L, bg = "#FEF3C7", part = "body") %>%
    flextable::color(i = 3L, j = 1L, color = "#92400E", part = "body") %>%
    flextable::bg(i = 4L, j = 1L, bg = "#E0E7FF", part = "body") %>%
    flextable::color(i = 4L, j = 1L, color = "#3730A3", part = "body") %>%
    flextable::bg(i = 5L, j = 1L, bg = "#F1F5F9", part = "body") %>%
    flextable::color(i = 5L, j = 1L, color = "#475569", part = "body") %>%
    flextable::bg(i = 6L, j = 1L, bg = "#E2E8F0", part = "body") %>%
    flextable::color(i = 6L, j = 1L, color = "#475569", part = "body") %>%
    flextable::border_remove() %>%
    flextable::hline(border = bdr_thin, part = "body") %>%
    flextable::vline(border = bdr_thin, part = "body") %>%
    flextable::hline_top(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "header") %>%
    flextable::hline_bottom(border = bdr_hdr, part = "body") %>%
    flextable::padding(padding.top = 2.5, padding.bottom = 2.5, padding.left = 3.5, padding.right = 3.5, part = "all") %>%
    flextable::valign(valign = "top", part = "body") %>%
    flextable::align(align = "left", part = "all") %>%
    flextable::width(width = round(target_width_dbl * c(0.18, 0.23, 0.23, 0.19, 0.17), 2)) %>%
    flextable::set_table_properties(layout = "fixed", opts_word = list(split = FALSE, repeat_headers = TRUE))
}

#' Editable Lookup Table for Expanding Short Intervention & Comparator Codes
#'
#' All expansions come directly from `aus_classifications_tb` / `Class_Comparator`.
#' If `override_csv_1L` exists on disk, it is loaded instead so manual tweaks persist.
#'
#' @param override_csv_1L Optional path to `vc_name_replacements.csv`.
#' @return Tibble with `Paper_id`, `Role` (`"intervention"` / `"comparator"`),
#'   `Raw_Name`, `Display_Name`, and `Note`.
#' @export
make_vc_name_map_tb <- function(override_csv_1L = NULL) {
  if (!is.null(override_csv_1L) && file.exists(override_csv_1L)) {
    return(readr::read_csv(override_csv_1L, col_types = readr::cols(.default = "c"), show_col_types = FALSE))
  }

  tibble::tribble(
    ~Paper_id, ~Role,          ~Raw_Name,                                   ~Display_Name,                                                                   ~Note,
    "438",     "intervention", "AFT",                                       "Adolescent-focused individual therapy (AFT)",                                   "From aus_classifications_tb",
    "438",     "comparator",   "AFT",                                       "Adolescent-focused individual therapy (AFT)",                                   "From Class_Comparator",
    "438",     "intervention", "FBT",                                       "Family-based therapy (FBT)",                                                    "From aus_classifications_tb",
    "499",     "intervention", "HYPE + Bef",                                "HYPE specialist BPD service + befriending (HYPE + Bef)",                        "Verify full HYPE/BPD & truncated text in aus_classifications_tb",
    "499",     "comparator",   "HYPE + Bef",                                "HYPE specialist BPD service + befriending (HYPE + Bef)",                        "Verify full HYPE/BPD & truncated text in aus_classifications_tb",
    "499",     "intervention", "HYPE + CAT",                                "HYPE specialist BPD service + weekly Cognitive Analytic Therapy (HYPE + CAT)",  "From aus_classifications_tb (verify HYPE/BPD acronym)",
    "499",     "comparator",   "YMHS + Bef",                                "General youth mental health service model + befriending (YMHS + Bef)",          "From Class_Comparator",
    "436",     "intervention", "Brief psychoeducation",                     "Brief psychoeducation (3 individual sessions)",                                 "From aus_classifications_tb",
    "436",     "intervention", "Carer psychoeducation",                     "Carer psychoeducation (8 group sessions, carers only)",                         "From aus_classifications_tb",
    "436",     "intervention", "CBT",                                       "Cognitive behavioural therapy (CBT; 20 individual sessions)",                     "From aus_classifications_tb",
    "436",     "intervention", "Family therapy",                            "Family therapy (18 individual family sessions)",                                "From aus_classifications_tb",
    "436",     "intervention", "Combined individual-group psychoeducation", "Psychoeducation (14 sessions: half group, half individual)",                    "From aus_classifications_tb",
    "440",     "intervention", "Group Triple P",                            "Group Triple P (Level 4 Positive Parenting Programme)",                           "From aus_classifications_tb",
    "440",     "intervention", "Individual Triple P",                       "Individual Triple P (Level 4 Positive Parenting Programme)",                      "From aus_classifications_tb",
    "449",     "intervention", "TF-CBT (adults)",                           "Trauma-focused CBT (TF-CBT) with psychologist (adults)",                        "From aus_classifications_tb",
    "449",     "intervention", "TF-CBT (children)",                         "Trauma-focused CBT (TF-CBT) with psychologist (children)",                      "From aus_classifications_tb",
    "432",     "intervention", "Psychoeducation",                           "MoodSwings 2.0 internet self-management: psychoeducation",                      "From aus_classifications_tb",
    "432",     "intervention", "Psychoeducation + CBT",                     "MoodSwings 2.0 internet self-management: psychoeducation + CBT",                "From aus_classifications_tb",
    "432",     "comparator",   "Forum",                                     "Moderated, asynchronous peer discussion forum only (active control)",           "From aus_classifications_tb"
  )
}


#' Build Visual-Comparison Pipeline Configuration
#'
#' Creates a structured configuration list for batch visual-comparison and reporting runs.
#'
#' @param batch_id_1L_chr Scalar character string identifying the visual-comparison batch run.
#' @param input_dir_1L_chr Scalar directory path containing raw input workbooks.
#' @param output_dir_1L_chr Scalar directory path where pipeline outputs and exports are written.
#' @param file_names_chr Named character vector of input workbook filenames.
#' @param sheet_names_chr Named character vector of worksheet names to read from input workbooks.
#' @param macro_cache_path_1L_chr Scalar file path to the cached macroeconomic index `.rds` file.
#' @param qa_overrides_tb Optional tibble of manual QA flag overrides keyed by `Paper_id` or grain.
#' @param exclude_interventions_chr Character vector of intervention labels to exclude from downstream analysis.
#' @param exclude_qa_pattern_1L_chr Scalar regular expression matching `QA_Flags` entries to exclude.
#' @param exclude_conv_statuses_chr Character vector of `Reviewer_Conversion_Status` values to exclude from downstream analysis.
#' @param t_low_aud_1L_dbl Numeric scalar lower willingness-to-pay threshold in AUD (e.g., 28,000 AUD/QALY).
#' @param t_high_aud_1L_dbl Numeric scalar upper willingness-to-pay threshold in AUD (e.g., 50,000 AUD/QALY).
#' @param wtp_aud_1L_dbl Numeric scalar reference willingness-to-pay threshold in AUD used for net monetary benefit evaluation.
#' @param prob_cut_1L_dbl Numeric scalar probability threshold used to classify probabilistic cost-effectiveness.
#' @param html_file_name_1L_chr Scalar character filename for the rendered HTML comparison report.
#' @param export_prefix_1L_chr Scalar character filename prefix used when exporting visual-comparison tables.
#' @param allow_ce_only_lgl Logical scalar; if `TRUE` (default), retains rows
#' @param exclude_neuromod_1L_lgl Logical scalar; if `TRUE`, records that
#'   neuromodulation arms are excluded by `make_cohort_ce_results_ls()`.
#'   Defaults to `FALSE`.
#' @param exclude_med_proc_1L_lgl Logical scalar; if `TRUE`, records that
#'   pharmacotherapy and `"Medications and procedures (out of scope)"` rows
#'   are excluded by `make_cohort_ce_results_ls()`. Defaults to `FALSE`.
#'   with any cost-effectiveness value, status, or reviewer code even when
#'   incremental cost/outcome fields are missing. If `FALSE`, restricts to rows
#'   with a complete cost-outcome-CE trio or `Dominant`/`Dominated` status.
#'
#' @return Named list of visual-comparison batch settings.
#' @export
make_vc_pipeline_config_ls <- function(
    batch_id_1L_chr,
    input_dir_1L_chr,
    output_dir_1L_chr,
    file_names_chr,
    sheet_names_chr,
    macro_cache_path_1L_chr,
    qa_overrides_tb = NULL,
    exclude_interventions_chr = character(0),
    exclude_qa_pattern_1L_chr = "DISAGREE|IMPLAUSIBLE",
    exclude_conv_statuses_chr = c("Implausible_Conversion", "Minor_Source_Diff"),
    t_low_aud_1L_dbl = 64000,
    t_high_aud_1L_dbl = 96000,
    wtp_aud_1L_dbl = 96000,
    prob_cut_1L_dbl = 0.6,
    html_file_name_1L_chr = "value_catalogue_9col_classified.html",
    export_prefix_1L_chr = "value_catalogue_classified",
    allow_ce_only_lgl = TRUE,
    exclude_neuromod_1L_lgl = FALSE,
    exclude_med_proc_1L_lgl = FALSE
) {
  stopifnot(
    is.character(batch_id_1L_chr), length(batch_id_1L_chr) == 1L, nzchar(batch_id_1L_chr),
    is.character(input_dir_1L_chr), length(input_dir_1L_chr) == 1L,
    is.character(output_dir_1L_chr), length(output_dir_1L_chr) == 1L,
    length(file_names_chr) == length(sheet_names_chr), length(file_names_chr) > 0L,
    is.logical(allow_ce_only_lgl), length(allow_ce_only_lgl) == 1L, !is.na(allow_ce_only_lgl),
    is.logical(exclude_neuromod_1L_lgl), length(exclude_neuromod_1L_lgl) == 1L, !is.na(exclude_neuromod_1L_lgl),
    is.logical(exclude_med_proc_1L_lgl), length(exclude_med_proc_1L_lgl) == 1L, !is.na(exclude_med_proc_1L_lgl)
  )

  list(
    batch_id_1L_chr           = batch_id_1L_chr,
    input_dir_1L_chr          = input_dir_1L_chr,
    output_dir_1L_chr         = output_dir_1L_chr,
    file_names_chr            = file_names_chr,
    sheet_names_chr           = sheet_names_chr,
    macro_cache_path_1L_chr   = macro_cache_path_1L_chr,
    qa_overrides_tb           = qa_overrides_tb,
    exclude_interventions_chr = exclude_interventions_chr,
    exclude_qa_pattern_1L_chr = exclude_qa_pattern_1L_chr,
    exclude_conv_statuses_chr = exclude_conv_statuses_chr,
    t_low_aud_1L_dbl          = t_low_aud_1L_dbl,
    t_high_aud_1L_dbl         = t_high_aud_1L_dbl,
    wtp_aud_1L_dbl            = wtp_aud_1L_dbl,
    prob_cut_1L_dbl           = prob_cut_1L_dbl,
    html_file_name_1L_chr     = html_file_name_1L_chr,
    export_prefix_1L_chr      = export_prefix_1L_chr,
    allow_ce_only_lgl         = allow_ce_only_lgl,
    exclude_neuromod_1L_lgl   = exclude_neuromod_1L_lgl,
    exclude_med_proc_1L_lgl   = exclude_med_proc_1L_lgl
  )
}

#' Build Interactive Visual-Comparison DataTable Widget
#'
#' Creates a colour-coded, filterable `DT::datatable` comparing pre- and post-harmonisation values with an optional reviewer guide.
#'
#' @param visual_compare_tb Tibble of row-level pre- and post-harmonisation values and QA flags built by `make_visual_compare_tb()`.
#' @param page_length_int Integer scalar number of rows per page in the visual-comparison DataTable.
#' @param scroll_y_chr Scalar CSS height string controlling vertical scrolling in the DataTable widget.
#' @param include_guide_lgl Logical scalar; whether to prepend the collapsible HTML reviewer guide above the interactive DataTable.
#' @param target_currency_chr Scalar three-letter ISO currency code for harmonised outputs (default `"AUD"`).
#' @param target_price_year_int Integer scalar target price year for inflation and PPP harmonisation (default `2024L`).
#'
#' @return An `htmlwidgets` `datatables` object.
#' @export
make_visual_compare_dt <- function(
    visual_compare_tb,
    page_length_int = 25L,
    scroll_y_chr = "62vh",
    include_guide_lgl = TRUE,
    target_currency_chr = "AUD",
    target_price_year_int = 2024L
) {
  df <- visual_compare_tb %>%
    dplyr::mutate(
      QA_Status = get_qa_status_chr(.data$QA_Flags),
      .after = "Outcome_Measure"
    )

  factor_cols <- intersect(c(
    "Paper_id", "Author_Year", "Country", "Perspective", "Time_Horizon", "Outcome_Measure",
    "QA_Status", "Source_Currency", "Source_Price_Year", "Conversion_Index_Track",
    "Cost_Point_Source", "Cost_CI_Source", "CE_CI_Source",
    "Cost_Effectiveness_Status", "Reviewer_Conversion_Status"
  ), names(df))

  df <- df %>%
    dplyr::mutate(dplyr::across(dplyr::all_of(factor_cols), ~ factor(as.character(.x))))

  id_cols <- c(
    "Paper_id", "Author_Year", "Perspective", "Time_Horizon", "Outcome_Measure",
    "QA_Status", "Final_Intervention", "Intervention", "Final_Comparator", "Comparator"
  )
  pricing_cols <- c(
    "Country", "Source_Currency", "Source_Price_Year",
    "Conversion_Index_Track", "Conversion_Factor_Applied"
  )
  cost_cols <- c(
    "Master_Orig_Cost", "Ext_Matched_Cost", "Cost_Pre_Conversion", "Incremental_Cost",
    "Cost_CI_Lower_Pre_Conversion", "Cost_CI_Upper_Pre_Conversion", "Cost_CI_Lower", "Cost_CI_Upper",
    "Cost_Point_Source", "Cost_CI_Source", "Matched_Cost_Ext_Text"
  )
  outcome_cols <- c(
    "Incremental_Outcome", "Ext_Matched_Outcome", "Outcome_CI_Lower", "Outcome_CI_Upper"
  )
  ce_cols <- c(
    "Master_Orig_CE", "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
    "CE_CI_Lower_Pre_Conversion", "CE_CI_Upper_Pre_Conversion", "CE_CI_Lower", "CE_CI_Upper",
    "CE_CI_Source", "Matched_CE_Ext_Text"
  )
  qa_cols <- c("Harmonisation_Flag", "Reviewer_Conversion_Status", "QA_Flags")
  raw_cols <- c(
    "Raw_Sum_Pricing", "Raw_Ext_Pricing", "Raw_Sum_Costs", "Raw_Sum_Out",
    "Raw_Sum_CE_2024", "Raw_Ext_Results", "Raw_Ext_ICER"
  )

  all_idx <- seq_len(ncol(df)) - 1L
  make_preset_btn <- function(label, keep_cols) {
    show_idx <- which(names(df) %in% keep_cols) - 1L
    hide_idx <- setdiff(all_idx, show_idx)
    list(extend = "colvisGroup", text = label, show = I(show_idx), hide = I(hide_idx))
  }

  long_text_cols <- intersect(c(
    "Final_Intervention", "Intervention", "Final_Comparator", "Comparator",
    "Matched_Cost_Ext_Text", "Matched_CE_Ext_Text",
    "Harmonisation_Flag", "QA_Flags", raw_cols
  ), names(df))
  long_text_idx <- which(names(df) %in% long_text_cols) - 1L

  scroll_cell_js <- DT::JS(
    "function(data, type, row, meta) {",
    "  if (type !== 'display' || data === null || data === '') return data;",
    "  var esc = $('<div>').text(data).html();",
    "  return '<div style=\"max-height:110px; overflow-y:auto; white-space:normal; min-width:220px; max-width:340px; font-size:12px; line-height:1.35;\">' + esc + '</div>';",
    "}"
  )

  col_defs <- if (length(long_text_idx) > 0L) {
    list(list(targets = I(long_text_idx), render = scroll_cell_js))
  } else {
    list()
  }

  dt <- DT::datatable(
    df,
    rownames   = FALSE,
    filter     = "top",
    extensions = c("Buttons", "ColReorder"),
    class      = "compact stripe hover cell-border",
    options    = list(
      dom             = "Bfrtip",
      pageLength      = page_length_int,
      lengthMenu      = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "All")),
      scrollX         = TRUE,
      scrollY         = scroll_y_chr,
      scrollCollapse  = TRUE,
      searchHighlight = TRUE,
      colReorder      = TRUE,
      autoWidth       = TRUE,
      columnDefs      = col_defs,
      buttons         = list(
        "pageLength",
        list(extend = "colvis", text = "Select Columns"),
        make_preset_btn("Cost + Raw",    c(id_cols, pricing_cols, cost_cols, "QA_Flags", "Raw_Sum_Pricing", "Raw_Ext_Pricing", "Raw_Sum_Costs", "Raw_Ext_Results")),
        make_preset_btn("Outcome + Raw", c(id_cols, outcome_cols, "QA_Flags", "Raw_Sum_Out", "Raw_Ext_Results")),
        make_preset_btn("CE + Raw",      c(id_cols, pricing_cols, ce_cols, "QA_Flags", "Raw_Sum_CE_2024", "Raw_Ext_ICER", "Raw_Ext_Results")),
        make_preset_btn("QA & Audit",    c(id_cols, pricing_cols, qa_cols, "Master_Orig_Cost", "Incremental_Cost", "Master_Orig_CE", "Cost_Effectiveness_Value")),
        make_preset_btn("All Columns",   names(df)),
        list(
          extend        = "csv",
          text          = "Export Filtered CSV",
          filename      = "visual_compare_filtered",
          exportOptions = list(columns = ":visible", modifier = list(search = "applied"))
        ),
        list(
          extend        = "excel",
          text          = "Export Filtered Excel",
          filename      = "visual_compare_filtered",
          exportOptions = list(columns = ":visible", modifier = list(search = "applied"))
        )
      )
    )
  )

  cost_ce_num_cols <- intersect(c(
    "Master_Orig_Cost", "Ext_Matched_Cost", "Cost_Pre_Conversion", "Incremental_Cost",
    "Cost_CI_Lower_Pre_Conversion", "Cost_CI_Upper_Pre_Conversion", "Cost_CI_Lower", "Cost_CI_Upper",
    "Master_Orig_CE", "Cost_Effectiveness_Value",
    "CE_CI_Lower_Pre_Conversion", "CE_CI_Upper_Pre_Conversion", "CE_CI_Lower", "CE_CI_Upper"
  ), names(df))

  if (length(cost_ce_num_cols) > 0L) {
    dt <- DT::formatRound(dt, columns = cost_ce_num_cols, digits = 2L, mark = ",")
  }
  if ("Conversion_Factor_Applied" %in% names(df)) {
    dt <- DT::formatRound(dt, columns = "Conversion_Factor_Applied", digits = 3L)
  }

  dt <- dt %>%
    DT::formatStyle(
      "QA_Status",
      backgroundColor = DT::styleEqual(c("Implausible", "Flagged", "Clean"), c("#f8d7da", "#fff3cd", "#d1e7dd")),
      fontWeight      = DT::styleEqual(c("Implausible", "Flagged"), c("bold", "bold"))
    )

  if ("Reviewer_Conversion_Status" %in% names(df)) {
    dt <- dt %>%
      DT::formatStyle(
        "Reviewer_Conversion_Status",
        backgroundColor = DT::styleEqual(
          c("Implausible_Conversion", "Minor_Source_Diff", "Aligned_With_Official"),
          c("#f8d7da", "#fff3cd", "#d1e7dd")
        )
      )
  }
  if ("Incremental_Cost" %in% names(df)) {
    dt <- dt %>% DT::formatStyle("Incremental_Cost", backgroundColor = "#eef6ff", fontWeight = "bold")
  }
  if ("Cost_Effectiveness_Value" %in% names(df)) {
    dt <- dt %>% DT::formatStyle("Cost_Effectiveness_Value", backgroundColor = "#eef6ff", fontWeight = "bold")
  }

  if (isTRUE(include_guide_lgl)) {
    dt <- htmlwidgets::prependContent(
      dt,
      make_reviewer_guide_html(
        visual_compare_tb     = visual_compare_tb,
        target_currency_chr   = target_currency_chr,
        target_price_year_int = target_price_year_int
      )
    )
  }

  dt
}

#' Build Row-Level Visual Comparison Table
#'
#' Assembles pre-conversion, post-conversion, source text, and QA status columns for reviewer inspection.
#'
#' @param harm_ls Named list returned by `make_ppp_cpi_harmonised_ls()`.
#' @param study_meta_tb Tibble of resolved study-level currency and price-year metadata built by `make_study_meta_tb()`.
#' @param updated_inputs_ls Named list of validated and cleaned input sheets (`summary` and `extended`).
#'
#' @return Tibble of row-level harmonisation comparisons and QA diagnostics.
#' @export
make_visual_compare_tb <- function(
    harm_ls,
    study_meta_tb,
    updated_inputs_ls
) {
  collapse_by_paper <- function(df, cols_chr, out_col) {
    if (is.null(df) || nrow(df) == 0L) {
      return(tibble::tibble(Paper_id = character(), !!out_col := character()))
    }
    present <- intersect(cols_chr, names(df))
    if (length(present) == 0L || !"Paper_id" %in% names(df)) {
      return(tibble::tibble(Paper_id = character(), !!out_col := character()))
    }
    txt_vec <- apply(df[, present, drop = FALSE], 1L, function(r) {
      v <- stringr::str_squish(as.character(r))
      paste(unique(v[!is.na(v) & nzchar(v)]), collapse = " | ")
    })
    tibble::tibble(Paper_id = as.character(df$Paper_id), .val = txt_vec) %>%
      dplyr::filter(!is.na(.data$Paper_id), nzchar(.data$.val)) %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::summarise(!!out_col := paste(unique(.data$.val), collapse = "\n---\n"), .groups = "drop")
  }

  sum_df <- updated_inputs_ls$summary
  ext_df <- updated_inputs_ls$extended
  ce_sum_cols <- if (!is.null(sum_df)) {
    get_summary_ce_result_cols(sum_df)
  } else {
    character()
  }

  raw_joins <- list(
    collapse_by_paper(sum_df, "Year of pricing & Discounting", "Raw_Sum_Pricing"),
    collapse_by_paper(ext_df, "Year_of_Pricing",               "Raw_Ext_Pricing"),
    collapse_by_paper(sum_df, "Raw_Sum_Costs_Col",             "Raw_Sum_Costs"),
    collapse_by_paper(sum_df, "Raw_Sum_Out_Col",               "Raw_Sum_Out"),
    collapse_by_paper(sum_df, ce_sum_cols,                     "Raw_Sum_CE_2024"),
    collapse_by_paper(ext_df, "Results",                       "Raw_Ext_Results"),
    collapse_by_paper(ext_df, "ICER_Text",                     "Raw_Ext_ICER")
  )

  out_tb <- harm_ls$master_ci_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::left_join(
      study_meta_tb %>%
        dplyr::select(dplyr::any_of(c("Paper_id", "Source_Price_Year", "Price_Year_Source"))) %>%
        dplyr::distinct(.data$Paper_id, .keep_all = TRUE),
      by = "Paper_id"
    )

  for (j_tb in raw_joins) {
    out_tb <- dplyr::left_join(out_tb, j_tb, by = "Paper_id")
  }

  out_tb
}

#' Extract Warning-Flagged Candidate Rows
#'
#' Filters master rows carrying validation warnings or Summary-vs-Extended discrepancies for targeted review.
#'
#' @param master_tb Tibble of Stage 1 master cost-effectiveness evaluations.
#' @param validation_tb Tibble of Stage 1 validation flags and diagnostic checks.
#' @param ce_comparison_tb Tibble comparing Summary versus Extended cost-effectiveness results across candidate rows.
#'
#' @return Tibble of warning-flagged candidate evaluations.
#' @export
make_warning_flagged_candidates_tb <- function(
    master_tb,
    validation_tb,
    ce_comparison_tb = NULL
) {
  active_warnings_tb <- validation_tb %>%
    dplyr::filter(.data$Severity == "Warning", .data$Count > 0L)

  flagged_rows_ls <- list()

  if ("Identical CE Value Across Perspectives" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Identical CE Value Across Perspectives"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Cost_Effectiveness_Value)) %>%
      dplyr::group_by(.data$Paper_id, .data$Statistic_Type, .data$Cost_Effectiveness_Value) %>%
      dplyr::filter(dplyr::n_distinct(.data$Perspective) > 1L) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(Warning_Check = "Identical CE Value Across Perspectives")
  }

  if ("Shared Cost Across Perspective/Horizon" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Shared Cost Across Perspective/Horizon"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Incremental_Cost)) %>%
      dplyr::group_by(.data$Paper_id, .data$Incremental_Cost) %>%
      dplyr::filter(
        dplyr::n_distinct(.data$Perspective) > 1L |
          dplyr::n_distinct(.data$Time_Horizon) > 1L
      ) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(Warning_Check = "Shared Cost Across Perspective/Horizon")
  }

  if ("Shared Outcome Across Comparison/Horizon" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Shared Outcome Across Comparison/Horizon"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Incremental_Outcome)) %>%
      dplyr::group_by(.data$Paper_id, .data$Outcome_Measure, .data$Incremental_Outcome) %>%
      dplyr::filter(
        dplyr::n_distinct(paste(.data$Final_Intervention, .data$Final_Comparator)) > 1L |
          dplyr::n_distinct(.data$Time_Horizon) > 1L
      ) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(Warning_Check = "Shared Outcome Across Comparison/Horizon")
  }

  if (length(flagged_rows_ls) == 0L) {
    return(
      master_tb %>%
        dplyr::slice(0L) %>%
        dplyr::mutate(Warning_Triggers = character())
    )
  }

  queue_tb <- dplyr::bind_rows(flagged_rows_ls) %>%
    dplyr::group_by(
      .data$Paper_id,
      .data$Perspective,
      .data$Time_Horizon,
      .data$Final_Intervention,
      .data$Final_Comparator,
      .data$Outcome_Measure,
      .data$Statistic_Type
    ) %>%
    dplyr::mutate(
      Warning_Triggers = paste(unique(.data$Warning_Check), collapse = "; ")
    ) %>%
    dplyr::select(-"Warning_Check") %>%
    dplyr::distinct() %>%
    dplyr::ungroup()

  if (!is.null(ce_comparison_tb) && nrow(ce_comparison_tb) > 0L) {
    join_keys <- intersect(
      names(queue_tb),
      c("Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type", "Final_Intervention", "Final_Comparator")
    )
    join_keys <- intersect(join_keys, names(ce_comparison_tb))
    add_cols <- setdiff(
      intersect(c("Source_Comparison_Status", "Ext_CE_Value", "Ext_CE_Status", "Ext_CE_Text"), names(ce_comparison_tb)),
      names(queue_tb)
    )
    if (length(add_cols) > 0L && length(join_keys) > 0L) {
      queue_tb <- queue_tb %>%
        dplyr::left_join(
          ce_comparison_tb %>%
            dplyr::select(dplyr::all_of(c(join_keys, add_cols))) %>%
            dplyr::distinct(dplyr::across(dplyr::all_of(join_keys)), .keep_all = TRUE),
          by = join_keys
        )
    }
  }

  queue_tb
}
