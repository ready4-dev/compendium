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

  data_tb %>%
    dplyr::mutate(
      Is_International = dplyr::coalesce(get_vec_typed(., "Is_International", "logical"), is_intl_lgl),
      CE_Probability = get_vec_typed(., "CE_Probability", "numeric"),
      Study_WTP_AUD = get_vec_typed(., "Study_WTP_AUD", "numeric"),
      Converted_WTP_AUD = get_vec_typed(., "Converted_WTP_AUD", "numeric"),
      SW_Quadrant = get_vec_typed(., "SW_Quadrant", "logical"),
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
      SW_Quadrant = dplyr::coalesce(
        get_optional_vec(., c("SW_Quadrant", "SW_Quadrant_lgl"), "logical"),
        FALSE
      ),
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
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl
) {
  wtp_ref_dbl  <- dplyr::coalesce(work_tb$.study_wtp_aud_dbl, work_tb$.ce_val_dbl)
  prob_wtp_dbl <- get_vec_typed(work_tb, ".prob_wtp_dbl", "numeric")
  is_intl_lgl <- dplyr::coalesce(work_tb$.is_intl_lgl, FALSE)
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

    work_tb$.stat_chr == "ICER" & work_tb$.ce_status_chr == "dominated" ~ "Not CE",
    work_tb$.stat_chr == "ICER" & work_tb$.sw_quad_lgl & !is.na(wtp_ref_dbl) &
      wtp_ref_dbl > t_low_aud_1L_dbl ~ "CE",
    work_tb$.stat_chr == "ICER" & work_tb$.sw_quad_lgl & !is.na(wtp_ref_dbl) &
      wtp_ref_dbl < t_low_aud_1L_dbl ~ "Not CE",

    work_tb$.stat_chr == "ICER" &
      (work_tb$.ce_status_chr == "dominant" | (!is.na(wtp_ref_dbl) & wtp_ref_dbl < t_low_aud_1L_dbl)) ~
      dplyr::case_when(
        prob_low_ge_lgl ~ "CE",
        prob_low_lt_lgl ~ "Uncertain",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_hi_dbl < t_low_aud_1L_dbl ~ "CE",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_lo_dbl >= t_low_aud_1L_dbl &
          work_tb$.ce_hi_dbl <= t_high_aud_1L_dbl ~ "Marginally CE",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_hi_dbl > t_high_aud_1L_dbl ~ "Uncertain",
        TRUE ~ "Uncertain"
      ),

    work_tb$.stat_chr == "ICER" & !is.na(wtp_ref_dbl) &
      wtp_ref_dbl >= t_low_aud_1L_dbl & wtp_ref_dbl <= t_high_aud_1L_dbl ~
      dplyr::case_when(
        prob_mid_ge_lgl ~ "Marginally CE",
        prob_mid_lt_lgl ~ "Uncertain",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_lo_dbl >= t_low_aud_1L_dbl &
          work_tb$.ce_hi_dbl <= t_high_aud_1L_dbl ~ "Marginally CE",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_hi_dbl > t_high_aud_1L_dbl ~ "Uncertain",
        TRUE ~ "Uncertain"
      ),

    # Above A$96,000 branch (SW-quadrant branch sits above this, so SW rows remain unaffected)
    work_tb$.stat_chr == "ICER" & !is.na(wtp_ref_dbl) & wtp_ref_dbl > t_high_aud_1L_dbl ~
      dplyr::case_when(
        is_intl_lgl & intl_gt_high_not_ce_1L_lgl ~ "Not CE",
        prob_high_lt_lgl ~ "Not CE",
        prob_high_ge_lgl ~ "Uncertain",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_lo_dbl > t_high_aud_1L_dbl ~ "Not CE",
        (!(prob_high_ge_lgl | prob_high_lt_lgl) & !work_tb$.has_ce_ci_lgl) ~ "Not CE",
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
#'
#' @return Character vector of completed cost-effectiveness classifications.
#' @export
make_sec_d_ce_chr <- function(
    work_tb,
    base_class_chr,
    t_low_aud_1L_dbl  = 64000,
    t_high_aud_1L_dbl = 96000,
    wtp_aud_1L_dbl    = 96000,
    prob_cut_1L_dbl   = 0.60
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

  intervention_link_tb <- result_label_tb %>%
    dplyr::filter(
      .data$Result_Entity_Type == "Intervention",
      !is.na(.data$Result_Entity_Label),
      stringr::str_detect(dplyr::coalesce(.data$Final_Result_Text, ""), ":"),
      !stringr::str_detect(
        stringr::str_to_lower(.data$Result_Entity_Label),
        "^(?:compared\\s+to|versus|vs\\.?|relative\\s+to|against|base\\s*case|primary|sensitivity|scenario|model|overall|total)\\b"
      )
    ) %>%
    dplyr::transmute(
      Paper_id                    = .data$Paper_id,
      Final_Result_Text           = .data$Final_Result_Text,
      Explicit_Intervention_Label = .data$Result_Entity_Label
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
