#' Classify Cost-Effectiveness Evaluation Rows Using Multi-Section Decision Rules
#'
#' Evaluates willingness-to-pay thresholds, dominance/inferiority statuses,
#' confidence intervals, probabilities of cost-effectiveness, and natural-unit
#' outcomes across decision sections A–D (`make_sec_a_ce_chr()` through
#' `make_sec_d_ce_chr()`) and flags rows requiring manual escalation.
#'
#' @param data_tb Data frame or tibble of economic evaluation slices.
#' @param t_low_aud_1L_dbl Lower willingness-to-pay threshold in AUD (default
#'   `64000`).
#' @param t_high_aud_1L_dbl Upper willingness-to-pay threshold in AUD (default
#'   `96000`).
#' @param wtp_aud_1L_dbl Primary willingness-to-pay threshold in AUD used for
#'   net monetary benefit and international checks (default `96000`).
#' @param prob_cut_1L_dbl Minimum probability threshold for cost-effectiveness
#'   classification (default `0.60`).
#' @param intl_gt_high_not_ce_1L_lgl Logical - classify all international
#'   results as not cost-effective when point estimate exceeds
#'   `t_high_aud_1L_dbl` (regardless of uncertainty bounds).
#'
#' @return `data_tb` with `CE_Classification` and `CE_Needs_Escalation_lgl`
#'   columns appended.
#' @export
add_ce_classifications <- function(
    data_tb,
    t_low_aud_1L_dbl  = 64000,
    t_high_aud_1L_dbl = 96000,
    wtp_aud_1L_dbl    = 96000,
    prob_cut_1L_dbl   = 0.60,
    intl_gt_high_not_ce_1L_lgl = TRUE
) {
  stopifnot(is.data.frame(data_tb))

  prob_raw_dbl <- get_vec_typed(data_tb, "CE_Probability", "numeric")
  prob_ce_dbl  <- dplyr::if_else(!is.na(prob_raw_dbl) & prob_raw_dbl > 1, prob_raw_dbl / 100, prob_raw_dbl)
  cost_p_dbl   <- get_vec_typed(data_tb, "Cost_P_Value", "numeric")
  cost_lo_dbl  <- get_vec_typed(data_tb, "Cost_CI_Lower", "numeric")
  cost_hi_dbl  <- get_vec_typed(data_tb, "Cost_CI_Upper", "numeric")
  out_p_dbl    <- get_vec_typed(data_tb, "Outcome_P_Value", "numeric")
  out_lo_dbl   <- get_vec_typed(data_tb, "Outcome_CI_Lower", "numeric")
  out_hi_dbl   <- get_vec_typed(data_tb, "Outcome_CI_Upper", "numeric")
  out_meas_chr <- stringr::str_to_upper(stringr::str_trim(
    dplyr::coalesce(get_vec_typed(data_tb, "Outcome_Measure", "character"), "")
  ))

  work_tb <- data_tb %>%
    dplyr::mutate(
      .stat_chr          = stringr::str_to_upper(stringr::str_trim(
        dplyr::coalesce(get_vec_typed(., "Statistic_Type", "character"), "")
      )),
      .ce_status_chr     = stringr::str_to_lower(stringr::str_trim(
        dplyr::coalesce(get_vec_typed(., "Cost_Effectiveness_Status", "character"), "")
      )),
      .ce_val_dbl        = get_vec_typed(., "Cost_Effectiveness_Value", "numeric"),
      .ce_lo_dbl         = get_vec_typed(., "CE_CI_Lower", "numeric"),
      .ce_hi_dbl         = get_vec_typed(., "CE_CI_Upper", "numeric"),
      .study_wtp_aud_dbl = get_vec_typed(., "Study_WTP_AUD", "numeric"),
      .conv_wtp_aud_dbl  = get_vec_typed(., "Converted_WTP_AUD", "numeric"),
      .prob_ce_dbl       = prob_ce_dbl,
      .prob_wtp_dbl = get_vec_typed(., "CE_Prob_WTP", "numeric"),
      .has_prob_lgl      = !is.na(.data$.prob_ce_dbl),
      .has_ce_ci_lgl     = !is.na(.data$.ce_lo_dbl) & !is.na(.data$.ce_hi_dbl),
      .inc_cost_dbl      = get_vec_typed(., "Incremental_Cost", "numeric"),
      .inc_out_dbl       = get_vec_typed(., "Incremental_Outcome", "numeric"),
      .is_intl_lgl       = get_vec_typed(., "Is_International", "logical"),
      .sw_quad_lgl       = get_vec_typed(., "SW_Quadrant", "logical"),
      .use_sec_b_lgl     = get_vec_typed(., "Use_Section_B_Manual", "logical"),
      .nat_out_lgl       = !.data$.stat_chr %in% c("ICER", "INMB", "NMB", "ROI") &
        !out_meas_chr %in% c("QALY", "QALYS", "DALY", "DALYS"),
      .use_sec_c_lgl     = get_vec_typed(., "Use_Section_C_Natural", "logical") | .data$.nat_out_lgl,
      .cost_dir_chr      = dplyr::case_when(
        (!is.na(cost_p_dbl) & cost_p_dbl < 0.05) | get_ci_excludes_zero(cost_lo_dbl, cost_hi_dbl) ~ dplyr::case_when(
          !is.na(.data$.inc_cost_dbl) & .data$.inc_cost_dbl < 0 ~ "lower",
          !is.na(.data$.inc_cost_dbl) & .data$.inc_cost_dbl > 0 ~ "higher",
          !is.na(cost_hi_dbl) & cost_hi_dbl < 0 ~ "lower",
          !is.na(cost_lo_dbl) & cost_lo_dbl > 0 ~ "higher",
          TRUE ~ "ns"
        ),
        TRUE ~ "ns"
      ),
      .qaly_dir_chr      = dplyr::case_when(
        (!is.na(out_p_dbl) & out_p_dbl < 0.05) | get_ci_excludes_zero(out_lo_dbl, out_hi_dbl) ~ dplyr::case_when(
          !is.na(.data$.inc_out_dbl) & .data$.inc_out_dbl > 0 ~ "higher",
          !is.na(.data$.inc_out_dbl) & .data$.inc_out_dbl < 0 ~ "lower",
          !is.na(out_lo_dbl) & out_lo_dbl > 0 ~ "higher",
          !is.na(out_hi_dbl) & out_hi_dbl < 0 ~ "lower",
          TRUE ~ "ns"
        ),
        TRUE ~ "ns"
      )
    )

  sec_a_chr <- make_sec_a_ce_chr(work_tb, t_low_aud_1L_dbl, t_high_aud_1L_dbl, prob_cut_1L_dbl)
  sec_b_chr <- make_sec_b_ce_chr(work_tb)
  sec_c_chr <- make_sec_c_ce_chr(work_tb)

  base_class_chr <- dplyr::case_when(
    work_tb$.use_sec_b_lgl ~ sec_b_chr,
    work_tb$.use_sec_c_lgl ~ sec_c_chr,
    TRUE                   ~ sec_a_chr
  )

  final_class_chr <- make_sec_d_ce_chr(
    work_tb           = work_tb,
    base_class_chr    = base_class_chr,
    t_low_aud_1L_dbl  = t_low_aud_1L_dbl,
    t_high_aud_1L_dbl = t_high_aud_1L_dbl,
    wtp_aud_1L_dbl    = wtp_aud_1L_dbl,
    prob_cut_1L_dbl   = prob_cut_1L_dbl,
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl
  )

  data_tb %>%
    dplyr::mutate(
      CE_Classification       = final_class_chr,
      CE_Needs_Escalation_lgl = stringr::str_detect(
        dplyr::coalesce(final_class_chr, ""),
        "judgement call|check with|Uncertain|Check calculated ICER"
      )
    )
}

#' Tag row-level EE types and mutually-exclusive keep flags per comparison
#' @param tb Classified cohort tibble containing `Statistic_Type`, `Outcome_Measure`, and `Final_Result_Text`.
#' @param ee_exclusive_chr Character vector of EE types where at most one may remain per comparison.
#' @param ee_priority_chr Character vector ranking preferred EE types when a conflict occurs.
#' @param treat_nb_as_cba_1L_lgl Logical scalar; if `TRUE`, maps `INMB`/`NMB` (`"NB"`) to `"CBA"`.
#' @param inherit_dom_cua_1L_chr Scope for unlabeled `Dominant`/`Dominated` ICER inheritance (`"paper"`, `"summary_row"`, or `"none"`).
#' @param dedup_within_cba_1L_lgl Logical scalar; if `TRUE`, keeps only the top `cba_stat_priority_chr` metric among retained CBA/NB rows.
#' @param cba_stat_priority_chr Character vector ranking `INMB`/`NMB`/`BCR`/`ROI` when `dedup_within_cba_1L_lgl = TRUE`.
#' @param utility_units_chr Character vector of utility outcome unit regex tokens treated as `CUA`.
#' @param group_cols_chr Character vector of comparison-identity columns used to form grouping keys.
#' @return Tibble `tb` with `EE_Type_Detail`, `EE_Type`, `.inherited_cua`, and `.keep_ee_lgl` added.
#' @export
add_ee_type_cols <- function(
    tb,
    ee_exclusive_chr        = c("CUA", "CBA"),
    ee_priority_chr         = c("CUA", "CBA", "CEA"),
    treat_nb_as_cba_1L_lgl  = TRUE,
    inherit_dom_cua_1L_chr  = c("paper", "summary_row", "none"),
    dedup_within_cba_1L_lgl = FALSE,
    cba_stat_priority_chr   = c("INMB", "NMB", "BCR", "ROI"),
    utility_units_chr       = c("qalys?", "dalys?", "halys?", "hlys?", "qale"),
    group_cols_chr          = c("Paper_id", ".summary_row_id", "Final_Intervention",
                                "Final_Comparator", "Time_Horizon", "Perspective")
) {
  inherit_dom_cua_1L_chr <- match.arg(inherit_dom_cua_1L_chr)
  grp_cols_chr <- intersect(group_cols_chr, names(tb))
  key_cols_chr <- paste0(".key_", grp_cols_chr)

  util_re_1L <- paste0("\\b(?:", paste(utility_units_chr, collapse = "|"), ")\\b")
  nr_re_1L   <- paste0(
    "^(?:(?:icer|icur|bcr|roi|inmb|nmb)\\s*[:=\\-\u2013\u2014]?\\s*)?",
    "(?:nr|not\\s+reported|n\\.?/?a\\.?)(?![a-z])"
  )
  nat_re_1L <- "(?:[$\u20ac\u00a3\u00a5]\\s*(?:[0-9,.]+\\s+|savings?\\s+|saved\\s+)?(?:per\\s+[a-z0-9]|/\\s*[a-z])|\\bcea\\b)"
  dom_re_1L  <- "\\b(?:dominant|dominated)\\b"

  tagged_tb <- tb |>
    dplyr::mutate(
      .st_up   = toupper(stringr::str_squish(dplyr::coalesce(as.character(.data$Statistic_Type), ""))),
      .om_chr  = stringr::str_squish(dplyr::coalesce(as.character(.data$Outcome_Measure), "")),
      .txt_chr = stringr::str_squish(dplyr::coalesce(as.character(.data$Final_Result_Text), "")),
      .is_nr   = grepl(nr_re_1L, .data$.txt_chr, ignore.case = TRUE, perl = TRUE),
      .is_util = (nzchar(.data$.om_chr) & grepl(util_re_1L, .data$.om_chr, ignore.case = TRUE)) |
        (!nzchar(.data$.om_chr) & grepl(util_re_1L, .data$.txt_chr, ignore.case = TRUE)),
      .txt_nat = grepl(nat_re_1L, .data$.txt_chr, ignore.case = TRUE, perl = TRUE),
      .is_dom  = grepl(dom_re_1L, .data$.txt_chr, ignore.case = TRUE, perl = TRUE),
      EE_Type_Detail = dplyr::case_when(
        .data$.is_nr                                                      ~ "Not_Reported",
        .data$.st_up %in% c("ICER", "ICUR") & .data$.is_util              ~ "CUA",
        .data$.st_up %in% c("ICER", "ICUR") &
          (nzchar(.data$.om_chr) | .data$.txt_nat)                        ~ "CEA",
        .data$.st_up %in% c("ICER", "ICUR")                               ~ "ICER_Unk",
        .data$.st_up %in% c("INMB", "NMB")                                ~ "NB",
        .data$.st_up %in% c("ROI", "BCR")                                 ~ "CBA_Ratio",
        TRUE                                                              ~ "Other"
      )
    )

  if (inherit_dom_cua_1L_chr == "paper") {
    tagged_tb <- tagged_tb |>
      dplyr::group_by(.data$Paper_id) |>
      dplyr::mutate(.ctx_cua = any(.data$EE_Type_Detail == "CUA")) |>
      dplyr::ungroup()
  } else if (inherit_dom_cua_1L_chr == "summary_row") {
    tagged_tb <- tagged_tb |>
      dplyr::group_by(.data$Paper_id, .data$.summary_row_id) |>
      dplyr::mutate(.ctx_cua = any(.data$EE_Type_Detail == "CUA")) |>
      dplyr::ungroup()
  } else {
    tagged_tb$.ctx_cua <- FALSE
  }

  tagged_tb <- tagged_tb |>
    dplyr::mutate(
      .inherited_cua = .data$EE_Type_Detail == "ICER_Unk" & .data$.is_dom & .data$.ctx_cua,
      EE_Type = dplyr::case_when(
        .data$.inherited_cua                                  ~ "CUA",
        .data$EE_Type_Detail == "NB" & treat_nb_as_cba_1L_lgl ~ "CBA",
        .data$EE_Type_Detail == "CBA_Ratio"                   ~ "CBA",
        TRUE                                                  ~ .data$EE_Type_Detail
      )
    )

  for (j in seq_along(grp_cols_chr)) {
    col_nm <- grp_cols_chr[j]
    tagged_tb[[key_cols_chr[j]]] <- if (col_nm == "Time_Horizon") {
      transform_horizon_key_chr(tagged_tb[[col_nm]])
    } else {
      dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(tolower(as.character(tagged_tb[[col_nm]]))), ""),
        "<NA>"
      )
    }
  }

  tagged_tb <- tagged_tb |>
    dplyr::group_by(dplyr::across(dplyr::all_of(key_cols_chr))) |>
    dplyr::mutate(
      .in_excl = .data$EE_Type %in% ee_exclusive_chr,
      .winner  = {
        ep_chr <- unique(.data$EE_Type[.data$.in_excl])
        if (length(ep_chr) > 1L) {
          rk_int <- match(ep_chr, ee_priority_chr)
          rk_int[is.na(rk_int)] <- length(ee_priority_chr) + 1L
          ep_chr[order(rk_int, match(ep_chr, ee_exclusive_chr))[1L]]
        } else if (length(ep_chr) == 1L) {
          ep_chr[1L]
        } else {
          NA_character_
        }
      },
      .keep_ee_lgl = !.data$.in_excl | (.data$EE_Type == .data$.winner)
    )

  if (dedup_within_cba_1L_lgl) {
    tagged_tb <- tagged_tb |>
      dplyr::mutate(
        .cba_here = .data$.keep_ee_lgl & .data$EE_Type %in% c("CBA", "NB"),
        .best_st  = if (any(.data$.cba_here)) {
          sr_int <- match(.data$.st_up[.data$.cba_here], cba_stat_priority_chr)
          sr_int[is.na(sr_int)] <- length(cba_stat_priority_chr) + 1L
          .data$.st_up[.data$.cba_here][which.min(sr_int)]
        } else {
          NA_character_
        },
        .keep_ee_lgl = .data$.keep_ee_lgl & (!.data$.cba_here | .data$.st_up == .data$.best_st)
      ) |>
      dplyr::select(-dplyr::all_of(c(".cba_here", ".best_st")))
  }

  tagged_tb |>
    dplyr::ungroup() |>
    dplyr::select(-dplyr::all_of(c(key_cols_chr, ".st_up", ".om_chr", ".txt_chr",
                                   ".is_nr", ".is_util", ".txt_nat", ".is_dom",
                                   ".ctx_cua", ".in_excl", ".winner")))
}

#' Integrate Clinical Effectiveness Evidence Into the Cost-Effectiveness Menu
#'
#' Harmonizes Planning Framework categories between `ce_menu_tb` and `eff_tb`
#' via [make_effectiveness_dist_tb()], attaches effectiveness summaries onto
#' matching menu strata, and appends effectiveness-only strata with placeholder
#' (`"—"`) cost-effectiveness cells.
#'
#' @param ce_menu_tb Cost-effectiveness menu summary tibble.
#' @param eff_tb Clinical effectiveness evidence tibble (or `NULL`).
#'
#' @return Integrated menu tibble with `Eff_Total`, `Effective_Overall`,
#'   `Variation_Features`, `Evidence_Sources`, and `In_CE_Dataset` columns, plus
#'   preserved cohort count attributes.
#' @export
add_effectiveness_to_menu_tb <- function(ce_menu_tb, eff_tb) {
  if (is.null(eff_tb) || !is.data.frame(eff_tb) || nrow(eff_tb) == 0L) {
    return(
      ce_menu_tb %>%
        dplyr::mutate(
          Eff_Total          = 0L,
          Effective_Overall  = "\u2014",
          Variation_Features = "\u2014",
          Evidence_Sources   = "\u2014",
          In_CE_Dataset      = TRUE
        )
    )
  }

  ce_pf_cats_chr <- unique(ce_menu_tb[["PF_Category"]])
  eff_dist_tb <- make_effectiveness_dist_tb(
    eff_tb                  = eff_tb,
    target_pf_cats_chr      = ce_pf_cats_chr,
    expand_pf_tokens_1L_lgl = isTRUE(attr(ce_menu_tb, "expanded_pf_cats"))
  )

  cat("\n=== PF Category Harmonization Check ===\n")
  cat("CE Menu PF Categories:\n")
  print(sort(ce_pf_cats_chr))
  cat("Effectiveness PF Categories:\n")
  print(sort(unique(eff_dist_tb[["PF_Category"]])))
  unmatched_pf_chr <- setdiff(sort(unique(eff_dist_tb[["PF_Category"]])), ce_pf_cats_chr)
  if (length(unmatched_pf_chr) > 0L) {
    cat("Effectiveness PF Categories not in CE Menu (will appear as new chapters):\n")
    print(unmatched_pf_chr)
  }

  make_norm_join_cols <- function(df) {
    df %>%
      dplyr::mutate(
        .j_pf    = stringr::str_to_lower(stringr::str_squish(.data[["PF_Category"]])),
        .j_itype = stringr::str_to_lower(stringr::str_squish(.data[["Intervention_Type"]])),
        .j_dis   = stringr::str_to_lower(stringr::str_squish(.data[["Disorder"]])),
        .j_pop   = stringr::str_to_lower(stringr::str_squish(.data[["Population"]])),
        .j_sev   = stringr::str_to_lower(stringr::str_squish(.data[["Severity"]]))
      )
  }

  join_keys_chr <- c(".j_pf", ".j_itype", ".j_dis", ".j_pop", ".j_sev")

  ce_keyed_tb  <- make_norm_join_cols(ce_menu_tb)
  eff_keyed_tb <- make_norm_join_cols(eff_dist_tb) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(join_keys_chr)), .keep_all = TRUE)

  eff_payload_tb <- eff_keyed_tb %>%
    dplyr::select(
      dplyr::all_of(join_keys_chr),
      "Eff_Total", "Effective_Overall", "Variation_Features",
      "Evidence_Sources", "Eff_Interventions"
    )

  ce_joined_tb <- ce_keyed_tb %>%
    dplyr::left_join(eff_payload_tb, by = join_keys_chr) %>%
    dplyr::mutate(
      Eff_Total          = dplyr::coalesce(.data[["Eff_Total"]], 0L),
      Effective_Overall  = dplyr::coalesce(.data[["Effective_Overall"]], "\u2014"),
      Variation_Features = dplyr::coalesce(.data[["Variation_Features"]], "\u2014"),
      Evidence_Sources   = dplyr::coalesce(.data[["Evidence_Sources"]], "\u2014"),
      Specific_Interventions = dplyr::if_else(
        !is.na(.data[["Specific_Interventions"]]) & .data[["Specific_Interventions"]] != "\u2014",
        .data[["Specific_Interventions"]],
        dplyr::coalesce(.data[["Eff_Interventions"]], "\u2014")
      ),
      In_CE_Dataset      = TRUE
    ) %>%
    dplyr::select(-dplyr::all_of(c(join_keys_chr, "Eff_Interventions")))

  eff_only_tb <- eff_keyed_tb %>%
    dplyr::anti_join(ce_keyed_tb, by = join_keys_chr) %>%
    dplyr::transmute(
      PF_Category            = .data[["PF_Category"]],
      Intervention_Type      = .data[["Intervention_Type"]],
      Intervention           = "Unspecified",
      Disorder               = .data[["Disorder"]],
      Severity               = .data[["Severity"]],
      Population             = .data[["Population"]],
      Aus_Papers             = 0L,
      Aus_Total              = 0L,
      Aus_CE_N               = 0L,
      Aus_Not_CE_N           = 0L,
      Aus_Unc_N              = 0L,
      Intl_Papers            = 0L,
      Intl_Total             = 0L,
      Intl_CE_N              = 0L,
      Intl_Not_CE_N          = 0L,
      Intl_Unc_N             = 0L,
      Nominated              = "\u2014",
      Specific_Interventions = dplyr::coalesce(.data[["Eff_Interventions"]], "\u2014"),
      Aus_Already_Assessed   = FALSE,
      Aus_CE_Str             = "\u2014",
      Aus_Not_CE_Str         = "\u2014",
      Aus_Unc_Str            = "\u2014",
      Intl_CE_Str            = "\u2014",
      Intl_Not_CE_Str        = "\u2014",
      Intl_Unc_Str           = "\u2014",
      Eff_Total              = .data[["Eff_Total"]],
      Effective_Overall      = .data[["Effective_Overall"]],
      Variation_Features     = .data[["Variation_Features"]],
      Evidence_Sources       = .data[["Evidence_Sources"]],
      In_CE_Dataset          = FALSE
    )

  combined_tb <- dplyr::bind_rows(ce_joined_tb, eff_only_tb) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )

  attr(combined_tb, "unique_aus_total")  <- attr(ce_menu_tb, "unique_aus_total")
  attr(combined_tb, "unique_intl_total") <- attr(ce_menu_tb, "unique_intl_total")
  attr(combined_tb, "expanded_pf_cats")  <- attr(ce_menu_tb, "expanded_pf_cats")
  attr(combined_tb, "unique_eff_total")  <- nrow(eff_tb)

  cat(sprintf(
    "\n=== Integrated Menu Summary ===\nCE strata matched to effectiveness: %d / %d\nEffectiveness-only strata added (with missing CE results): %d\nTotal integrated menu rows: %d\n",
    sum(ce_joined_tb[["Eff_Total"]] > 0L), nrow(ce_joined_tb),
    nrow(eff_only_tb),
    nrow(combined_tb)
  ))

  combined_tb
}

#' Append a horizon-matched CE probability to a segmented result string
#'
#' Extracts a probability annotation matching `horizon_chr` (for example,
#' `"96% (1-year)"` inside a shared tail such as
#' `"81% (3-month); 96% (1-year)"`) and appends it to `seg_chr`. Spaces and
#' hyphens in `horizon_chr` are matched interchangeably using word boundaries so
#' `"1 year"` matches `"(1-year)"` without matching `"(31-year)"`.
#'
#' @param seg_chr Character scalar containing a single horizon-specific result
#'   segment.
#' @param horizon_chr Character scalar naming the target time horizon (for
#'   example, `"1 year"` or `"3-month"`).
#' @param prob_tail_chr Character scalar containing the shared probability tail
#'   from a multi-horizon cell.
#' @param prob_prefix_chr Character scalar label prefixed to the matched
#'   probability. Falls back to `"CE probability"` when `NA` or empty.
#'
#' @return A character scalar equal to `seg_chr` with the matched probability
#'   appended (separated by a space), or `seg_chr` unchanged if no match is
#'   found or `horizon_chr` / `prob_tail_chr` is `NA` or empty.
#' @keywords internal
add_horizon_prob <- function(seg_chr, horizon_chr, prob_tail_chr, prob_prefix_chr) {
  if (is.na(horizon_chr) || !nzchar(horizon_chr) ||
      is.na(prob_tail_chr) || !nzchar(prob_tail_chr)) {
    return(seg_chr)
  }
  h_norm  <- stringr::str_replace_all(stringr::str_squish(horizon_chr), "[\\s-]+", " ")
  h_parts <- strsplit(h_norm, " ", fixed = TRUE)[[1]]
  h_esc   <- paste(
    stringr::str_replace_all(h_parts, "([\\[\\]{}()+*^$.|\\\\?-])", "\\\\\\1"),
    collapse = "[\\s-]+"
  )
  p_hit <- stringr::str_extract(
    prob_tail_chr,
    stringr::regex(
      paste0("\\d+(?:\\.\\d+)?%\\s*\\([^\\)]*\\b", h_esc, "\\b[^\\)]*\\)"),
      ignore_case = TRUE
    )
  )
  if (!is.na(p_hit)) {
    lbl <- if (!is.na(prob_prefix_chr) && nzchar(prob_prefix_chr)) prob_prefix_chr else "CE probability"
    paste0(seg_chr, " ", lbl, ": ", p_hit)
  } else {
    seg_chr
  }
}

#' Attach Cleaned Intervention Descriptions From Source Tables
#'
#' Normalizes an existing description column on `hq_tb` when present, or joins
#' Australian and international intervention/comparator metadata tables
#' (`aus_ic_tb`, `intl_ic_tb`) using multi-criteria arm, acronym, quality,
#' and taxonomy similarity scoring to disambiguate multi-arm studies.
#'
#' @param hq_tb High-quality evaluation tibble.
#' @param aus_ic_tb Optional Australian intervention/comparator metadata tibble.
#' @param intl_ic_tb Optional international intervention/comparator metadata
#'   tibble.
#'
#' @return `hq_tb` with `Intervention_Description_Clean` populated.
#' @export
add_intervention_descriptions_tb <- function(hq_tb, aus_ic_tb = NULL, intl_ic_tb = NULL) {
  clean_desc_chr <- function(x) {
    x %>%
      as.character() %>%
      stringr::str_replace_all("[\\r\\n\\t]+", " ") %>%
      stringr::str_squish()
  }

  norm_col_names_chr <- function(nms) {
    nms %>%
      stringr::str_to_lower() %>%
      stringr::str_replace_all("[^a-z0-9]+", "_") %>%
      stringr::str_replace_all("^_|_$", "")
  }

  split_numbered_subarms_chr <- function(txt_1L) {
    if (is.na(txt_1L) || !nzchar(txt_1L)) return(character(0L))
    if (!stringr::str_detect(txt_1L, "^\\s*\\(?\\d{1,2}[\\.)]\\s+")) {
      return(stringr::str_squish(txt_1L))
    }
    parts <- unlist(stringr::str_split(
      txt_1L,
      "\\s*\\|\\s*(?=\\(?\\d{1,2}[\\.)]\\s+)|(?<=[\\.;])\\s+(?=\\(?\\d{1,2}[\\.)]\\s+)"
    ))
    parts <- stringr::str_squish(parts)
    parts[nzchar(parts)]
  }

  strip_arm_num_chr <- function(x) {
    x %>%
      stringr::str_to_lower() %>%
      stringr::str_remove("^\\s*\\(?\\d{1,2}\\)\\s*") %>%
      stringr::str_remove("^\\s*\\d{1,2}\\.\\s+") %>%
      stringr::str_squish()
  }

  get_arm_num_chr <- function(x) {
    s <- stringr::str_squish(as.character(x))
    m1 <- stringr::str_match(s, "^\\(?(\\d{1,2})[\\.)]\\s*")[, 2L]
    m2 <- stringr::str_match(
      stringr::str_to_lower(s),
      "\\b(?:arm|group|int(?:ervention)?|comp(?:arison)?|option|strategy)\\s*#?\\s*(\\d{1,2})\\b"
    )[, 2L]
    dplyr::coalesce(m1, m2)
  }

  get_acronyms_ls <- function(chr_vec) {
    lapply(as.character(chr_vec), function(s) {
      if (is.na(s) || !nzchar(s)) return(character(0L))
      m <- stringr::str_match_all(s, "\\(([A-Za-z][A-Za-z0-9\\-]{1,10})\\)")[[1L]]
      ac <- if (nrow(m) > 0L) stringr::str_to_lower(m[, 2L]) else character(0L)
      unique(setdiff(ac, c("e.g", "i.e", "etc", "tau", "cau", "tr", "cyp", "ns")))
    })
  }

  get_word_tokens_ls <- function(chr_vec) {
    stopwords_chr <- c(
      "the", "and", "for", "with", "plus", "tau", "cau", "care", "usual",
      "treatment", "therapy", "group", "session", "sessions", "weeks", "week",
      "month", "months", "year", "years", "added", "based", "program", "programme"
    )
    lapply(stringr::str_to_lower(chr_vec), function(s) {
      if (is.na(s) || !nzchar(s)) return(character(0L))
      w <- unlist(stringr::str_split(s, "[^a-z0-9]+"))
      unique(w[nchar(w) >= 2L & !w %in% stopwords_chr & !stringr::str_detect(w, "^\\d+$")])
    })
  }

  collapse_text_cols_chr <- function(df, cols_chr) {
    if (length(cols_chr) == 0L) return(rep("", nrow(df)))
    apply(df[, cols_chr, drop = FALSE], 1L, function(r) {
      vals <- stringr::str_squish(as.character(r))
      vals <- vals[!is.na(vals) & nzchar(vals) & !vals %in% c("NA", "\u2014", "-")]
      if (length(vals) == 0L) "" else paste(unique(vals), collapse = " | ")
    })
  }

  desc_norm_candidates_chr <- c(
    "intervention_description", "intervention_desc", "description", "specific_intervention"
  )

  hq_norm_nms  <- norm_col_names_chr(names(hq_tb))
  existing_idx <- match(desc_norm_candidates_chr, hq_norm_nms)
  existing_idx <- existing_idx[!is.na(existing_idx)]

  if (length(existing_idx) > 0L) {
    existing_col_1L <- names(hq_tb)[existing_idx[1L]]
    cleaned_vec <- clean_desc_chr(hq_tb[[existing_col_1L]])
    non_empty_n <- sum(!is.na(cleaned_vec) & nzchar(cleaned_vec) & !cleaned_vec %in% c("NA", "\u2014", "-"))
    if (non_empty_n > 0L) {
      hq_tb[["Intervention_Description_Clean"]] <- dplyr::if_else(
        is.na(cleaned_vec) | !nzchar(cleaned_vec) | cleaned_vec %in% c("NA", "\u2014", "-"),
        NA_character_,
        transform_to_clean_single_desc(cleaned_vec)
      )
      cat(sprintf("Using existing description column '%s' (%d/%d rows populated).\n", existing_col_1L, non_empty_n, nrow(hq_tb)))
      return(hq_tb)
    }
  }

  detect_arm_cols_chr <- function(nms, norm_nms, exclude_actual_chr = character()) {
    keep <- stringr::str_detect(norm_nms, "interv|arm|strateg|treat|option|program|model|label|name|title|desc|note|comment") &
      !stringr::str_detect(norm_nms, "code|type|cat|class|compar|control|paper|study|ref|author|journal|year|icer|cost|qaly|daly|effect|nomin|ce_|quality|cohort") &
      !(nms %in% exclude_actual_chr)
    nms[keep]
  }

  class_norm_candidates_chr <- c(
    "cohort", "intervention_description_code", "class_pf_category", "pf_category",
    "class_spt_code", "sub_category", "class_disorder_code", "disorder",
    "class_severity_code", "severity", "class_pop_age_code", "population_age_code",
    "effective", "nominated", "ce_classification", "quality"
  )

  hq_name_map  <- stats::setNames(names(hq_tb), hq_norm_nms)
  paper_key_1L <- intersect(c("paper_id", "study_id", "ref_id", "citation", "author_year", "id"), hq_norm_nms)[1L]

  prepare_single_ic_tb <- function(ic_df, source_cohort_1L) {
    if (is.null(ic_df) || !is.data.frame(ic_df) || nrow(ic_df) == 0L) return(NULL)
    ic_norm <- norm_col_names_chr(names(ic_df))
    d_idx   <- match(desc_norm_candidates_chr, ic_norm)
    d_idx   <- d_idx[!is.na(d_idx)]
    p_idx   <- match(c("paper_id", "study_id", "ref_id", "citation", "author_year", "id"), ic_norm)
    p_idx   <- p_idx[!is.na(p_idx)]
    if (length(d_idx) == 0L || length(p_idx) == 0L) return(NULL)

    d_col_1L   <- names(ic_df)[d_idx[1L]]
    p_col_1L   <- names(ic_df)[p_idx[1L]]
    arm_cols   <- detect_arm_cols_chr(names(ic_df), ic_norm, exclude_actual_chr = d_col_1L)
    role_col   <- names(ic_df)[stringr::str_detect(ic_norm, "^(role|arm_type|arm_role|group_type|intervention_or_comparator)$")][1L]
    qual_col   <- names(ic_df)[stringr::str_detect(ic_norm, "^quality$")][1L]
    ic_map     <- stats::setNames(names(ic_df), ic_norm)
    shared_cls <- intersect(class_norm_candidates_chr, intersect(hq_norm_nms, ic_norm))

    out <- tibble::tibble(
      .source_cohort = rep(source_cohort_1L, nrow(ic_df)),
      .paper_norm    = stringr::str_to_lower(stringr::str_squish(as.character(ic_df[[p_col_1L]]))),
      .desc_val      = clean_desc_chr(ic_df[[d_col_1L]]),
      .arm_text      = collapse_text_cols_chr(ic_df, arm_cols),
      .role_val      = if (!is.na(role_col)) stringr::str_to_lower(stringr::str_squish(as.character(ic_df[[role_col]]))) else rep(NA_character_, nrow(ic_df)),
      .qual_val      = if (!is.na(qual_col)) stringr::str_to_upper(stringr::str_squish(as.character(ic_df[[qual_col]]))) else rep(NA_character_, nrow(ic_df))
    )
    for (cn in class_norm_candidates_chr) {
      out[[cn]] <- if (cn %in% shared_cls) as.character(ic_df[[ic_map[[cn]]]]) else rep(NA_character_, nrow(ic_df))
    }

    out %>%
      dplyr::filter(
        !is.na(.data[[".paper_norm"]]), nzchar(.data[[".paper_norm"]]),
        !is.na(.data[[".desc_val"]]), nzchar(.data[[".desc_val"]]),
        !.data[[".desc_val"]] %in% c("NA", "\u2014", "-")
      ) %>%
      dplyr::mutate(.sub_arms = lapply(.data[[".desc_val"]], split_numbered_subarms_chr)) %>%
      tidyr::unnest(".sub_arms") %>%
      dplyr::mutate(.desc_val = .data[[".sub_arms"]]) %>%
      dplyr::select(-".sub_arms")
  }

  ic_valid_tb <- dplyr::bind_rows(
    prepare_single_ic_tb(aus_ic_tb,  "Australia"),
    prepare_single_ic_tb(intl_ic_tb, "International")
  )

  if (is.null(ic_valid_tb) || nrow(ic_valid_tb) == 0L || is.na(paper_key_1L)) {
    fallback_col_1L <- get_first_col_chr(hq_tb, c("Final_Intervention", "Intervention"))
    hq_tb[["Intervention_Description_Clean"]] <- if (!is.na(fallback_col_1L)) {
      transform_to_clean_single_desc(clean_desc_chr(hq_tb[[fallback_col_1L]]))
    } else {
      NA_character_
    }
    return(hq_tb)
  }

  hq_arm_cols_chr  <- detect_arm_cols_chr(names(hq_tb), hq_norm_nms)
  hq_comp_cols_chr <- names(hq_tb)[
    stringr::str_detect(hq_norm_nms, "compar|control") &
      !stringr::str_detect(hq_norm_nms, "code|type|cat|class|id")
  ]
  hq_other_text_cols_chr <- setdiff(
    names(hq_tb)[!stringr::str_detect(hq_norm_nms, "paper|study|ref|author|journal|year|compar|control|cohort|quality|ce_")],
    hq_arm_cols_chr
  )
  shared_class_norm_chr <- intersect(class_norm_candidates_chr, hq_norm_nms)

  ic_arm_base_chr <- strip_arm_num_chr(ic_valid_tb[[".arm_text"]])
  ic_arm_num_chr  <- dplyr::coalesce(get_arm_num_chr(ic_valid_tb[[".arm_text"]]), get_arm_num_chr(ic_valid_tb[[".desc_val"]]))
  ic_acronyms_ls  <- get_acronyms_ls(paste(ic_valid_tb[[".arm_text"]], ic_valid_tb[[".desc_val"]]))
  ic_tokens_ls    <- get_word_tokens_ls(paste(ic_valid_tb[[".arm_text"]], ic_valid_tb[[".desc_val"]]))

  hq_paper_norm_chr <- stringr::str_to_lower(stringr::str_squish(as.character(hq_tb[[hq_name_map[[paper_key_1L]]]])))
  hq_cohort_chr     <- if ("Cohort" %in% names(hq_tb)) stringr::str_squish(as.character(hq_tb[["Cohort"]])) else rep(NA_character_, nrow(hq_tb))
  hq_arm_text_chr   <- collapse_text_cols_chr(hq_tb, hq_arm_cols_chr)
  hq_other_text_chr <- collapse_text_cols_chr(hq_tb, hq_other_text_cols_chr)
  hq_comp_text_chr  <- collapse_text_cols_chr(hq_tb, hq_comp_cols_chr)
  hq_arm_base_chr   <- strip_arm_num_chr(hq_arm_text_chr)
  hq_comp_base_chr  <- strip_arm_num_chr(hq_comp_text_chr)
  hq_arm_num_chr    <- get_arm_num_chr(paste(hq_arm_text_chr, hq_other_text_chr))
  hq_tokens_ls      <- get_word_tokens_ls(paste(hq_arm_text_chr, hq_other_text_chr))
  hq_comp_tokens_ls <- get_word_tokens_ls(hq_comp_text_chr)

  hq_group_key_chr <- paste(dplyr::coalesce(hq_cohort_chr, "All"), hq_paper_norm_chr, sep = " || ")
  hq_by_group_ls   <- split(seq_len(nrow(hq_tb)), hq_group_key_chr)
  ic_by_paper_ls   <- split(seq_len(nrow(ic_valid_tb)), ic_valid_tb[[".paper_norm"]])

  matched_desc_chr    <- rep(NA_character_, nrow(hq_tb))
  disambiguated_n_int <- 0L

  for (g_key in names(hq_by_group_ls)) {
    hq_rows <- hq_by_group_ls[[g_key]]
    p_key   <- hq_paper_norm_chr[hq_rows[1L]]
    coh_1L  <- hq_cohort_chr[hq_rows[1L]]

    if (is.na(p_key) || !nzchar(p_key) || is.null(ic_by_paper_ls[[p_key]])) next

    cand_rows <- ic_by_paper_ls[[p_key]]
    if (!is.na(coh_1L) && nzchar(coh_1L)) {
      coh_cand <- cand_rows[ic_valid_tb[[".source_cohort"]][cand_rows] == coh_1L]
      if (length(coh_cand) > 0L) cand_rows <- coh_cand
    }

    cand_descs <- ic_valid_tb[[".desc_val"]][cand_rows]

    if (length(unique(cand_descs)) == 1L) {
      matched_desc_chr[hq_rows] <- cand_descs[1L]
      next
    }

    score_mat <- matrix(0, nrow = length(hq_rows), ncol = length(cand_rows))

    for (r in seq_along(hq_rows)) {
      i <- hq_rows[r]
      for (k in seq_along(cand_rows)) {
        j <- cand_rows[k]
        sc <- 0

        role_val <- ic_valid_tb[[".role_val"]][j]
        if (!is.na(role_val) && stringr::str_detect(role_val, "compar|control|tau|usual care")) {
          sc <- sc - 80
        }
        if (nzchar(hq_comp_base_chr[i]) && nchar(hq_comp_base_chr[i]) >= 3L) {
          ic_full_low <- stringr::str_to_lower(paste(ic_arm_base_chr[j], ic_valid_tb[[".desc_val"]][j]))
          if (stringr::str_detect(ic_full_low, stringr::fixed(hq_comp_base_chr[i])) &&
              (!nzchar(hq_arm_base_chr[i]) || !stringr::str_detect(hq_arm_base_chr[i], stringr::fixed(hq_comp_base_chr[i])))) {
            sc <- sc - 70
          }
        }
        if (length(hq_comp_tokens_ls[[i]]) > 0L && length(ic_acronyms_ls[[j]]) > 0L) {
          comp_ac_hits <- length(intersect(hq_comp_tokens_ls[[i]], ic_acronyms_ls[[j]]))
          if (comp_ac_hits > 0L) sc <- sc - (65 * comp_ac_hits)
        }

        q_val <- ic_valid_tb[[".qual_val"]][j]
        if (!is.na(q_val) && identical(q_val, "H")) sc <- sc + 20

        if (nzchar(hq_arm_base_chr[i]) && nzchar(ic_arm_base_chr[j])) {
          if (identical(hq_arm_base_chr[i], ic_arm_base_chr[j])) {
            sc <- sc + 100
          } else if (stringr::str_detect(ic_arm_base_chr[j], stringr::fixed(hq_arm_base_chr[i])) ||
                     stringr::str_detect(hq_arm_base_chr[i], stringr::fixed(ic_arm_base_chr[j]))) {
            sc <- sc + 55
          }
        }
        if (length(hq_tokens_ls[[i]]) > 0L && length(ic_acronyms_ls[[j]]) > 0L) {
          ac_hits <- length(intersect(hq_tokens_ls[[i]], ic_acronyms_ls[[j]]))
          if (ac_hits > 0L) sc <- sc + (65 * ac_hits)
        }

        if (!is.na(hq_arm_num_chr[i]) && !is.na(ic_arm_num_chr[j])) {
          if (identical(hq_arm_num_chr[i], ic_arm_num_chr[j])) {
            sc <- sc + 50
          } else {
            sc <- sc - 50
          }
        }

        for (cn in shared_class_norm_chr) {
          hv <- stringr::str_to_lower(stringr::str_squish(as.character(hq_tb[[hq_name_map[[cn]]]][i])))
          iv <- stringr::str_to_lower(stringr::str_squish(as.character(ic_valid_tb[[cn]][j])))
          if (!is.na(hv) && !is.na(iv) && nzchar(hv) && nzchar(iv) &&
              !hv %in% c("na", "unspecified", "none / na") && !iv %in% c("na", "unspecified", "none / na")) {
            if (identical(hv, iv)) {
              sc <- sc + 15
            } else {
              h_toks <- stringr::str_squish(unlist(stringr::str_split(hv, "\\s*[|,]\\s*")))
              i_toks <- stringr::str_squish(unlist(stringr::str_split(iv, "\\s*[|,]\\s*")))
              ov <- length(intersect(h_toks, i_toks))
              if (ov > 0L) {
                sc <- sc + (10 * ov)
              } else {
                sc <- sc - 8
              }
            }
          }
        }

        if (length(hq_tokens_ls[[i]]) > 0L && length(ic_tokens_ls[[j]]) > 0L) {
          w_ov <- length(intersect(hq_tokens_ls[[i]], ic_tokens_ls[[j]]))
          sc <- sc + (4 * w_ov)
        }

        score_mat[r, k] <- sc
      }
    }

    if (length(hq_rows) > 1L) {
      for (r in seq_along(hq_rows)) {
        for (k in seq_along(cand_rows)) {
          if (r == k) score_mat[r, k] <- score_mat[r, k] + 0.5
        }
      }

      assigned_r <- logical(length(hq_rows))
      used_k     <- logical(length(cand_rows))

      while (!all(assigned_r) && !all(used_k)) {
        avail_mat <- score_mat
        avail_mat[assigned_r, ] <- -Inf
        avail_mat[, used_k]     <- -Inf
        best_pos <- which(avail_mat == max(avail_mat), arr.ind = TRUE)[1L, ]
        r_best <- best_pos[1L]
        k_best <- best_pos[2L]
        matched_desc_chr[hq_rows[r_best]] <- cand_descs[k_best]
        assigned_r[r_best] <- TRUE
        used_k[k_best]     <- TRUE
        disambiguated_n_int <- disambiguated_n_int + 1L
      }

      for (r in which(!assigned_r)) {
        best_descs <- unique(cand_descs[score_mat[r, ] == max(score_mat[r, ])])
        matched_desc_chr[hq_rows[r]] <- paste(best_descs, collapse = " || ")
      }
    } else {
      best_descs <- unique(cand_descs[score_mat[1L, ] == max(score_mat[1L, ])])
      if (length(best_descs) < length(unique(cand_descs))) {
        disambiguated_n_int <- disambiguated_n_int + 1L
      }
      matched_desc_chr[hq_rows[1L]] <- paste(best_descs, collapse = " || ")
    }
  }

  cat_prefix_cols_chr <- intersect(
    c("Intervention_Description_Code", "Final_Intervention", "Class_SPT_Code", "Sub_Category", "Class_PF_Category"),
    names(hq_tb)
  )

  matched_desc_chr <- vapply(seq_along(matched_desc_chr), function(idx) {
    val <- matched_desc_chr[idx]
    if (is.na(val)) return(NA_character_)
    row_prefixes <- if (length(cat_prefix_cols_chr) > 0L) {
      unlist(stringr::str_split(as.character(unlist(hq_tb[idx, cat_prefix_cols_chr, drop = TRUE])), "\\s*[|,]\\s*"))
    } else {
      character(0L)
    }
    parts <- unlist(stringr::str_split(val, stringr::fixed(" || ")))
    parts_clean <- transform_to_clean_single_desc(parts, extra_prefixes_chr = row_prefixes)
    paste(unique(parts_clean), collapse = " || ")
  }, character(1L))

  aus_matched_n  <- sum(!is.na(matched_desc_chr) & hq_cohort_chr == "Australia", na.rm = TRUE)
  intl_matched_n <- sum(!is.na(matched_desc_chr) & hq_cohort_chr == "International", na.rm = TRUE)

  cat(sprintf(
    "Joined CE descriptions: %d/%d Australian rows and %d/%d International rows matched (%d multi-arm rows disambiguated).\n",
    aus_matched_n,  sum(hq_cohort_chr == "Australia", na.rm = TRUE),
    intl_matched_n, sum(hq_cohort_chr == "International", na.rm = TRUE),
    disambiguated_n_int
  ))

  hq_tb[["Intervention_Description_Clean"]] <- matched_desc_chr
  hq_tb
}

#' Integrate Stakeholder Nominations Into the Integrated Menu Table
#'
#' Harmonizes Planning Framework categories between `base_menu_tb` and `nom_tb`
#' via [make_nominations_dist_tb()], updates `Nominated` flags and
#' `Specific_Interventions` labels on matching strata, and appends
#' nomination-only strata with placeholder (`"—"`) CE and effectiveness cells.
#'
#' @param base_menu_tb Integrated menu tibble (from [add_effectiveness_to_menu_tb()]).
#' @param nom_tb Stakeholder nominations tibble (or `NULL`).
#' @param exclude_med_neuro_1L_lgl Logical scalar passed to
#'   [make_nominations_dist_tb()] to exclude medication and neuromodulation
#'   nominations (default `TRUE`).
#'
#' @return Updated menu tibble with nominations merged and attributes preserved.
#' @export
add_nominations_to_menu_tb <- function(base_menu_tb, nom_tb, exclude_med_neuro_1L_lgl = TRUE) {
  if (is.null(nom_tb) || !is.data.frame(nom_tb) || nrow(nom_tb) == 0L) {
    return(base_menu_tb)
  }

  existing_pf_cats_chr <- unique(base_menu_tb[["PF_Category"]])
  nom_dist_tb <- make_nominations_dist_tb(
    nom_tb                   = nom_tb,
    target_pf_cats_chr       = existing_pf_cats_chr,
    expand_pf_tokens_1L_lgl  = isTRUE(attr(base_menu_tb, "expanded_pf_cats")),
    exclude_med_neuro_1L_lgl = exclude_med_neuro_1L_lgl
  )

  cat("\n=== Nominations PF Category Harmonization Check ===\n")
  print(sort(unique(nom_dist_tb[["PF_Category"]])))
  unmatched_nom_pf_chr <- setdiff(sort(unique(nom_dist_tb[["PF_Category"]])), existing_pf_cats_chr)
  if (length(unmatched_nom_pf_chr) > 0L) {
    cat("Nomination PF Categories not yet in menu (will appear as new chapters):\n")
    print(unmatched_nom_pf_chr)
  }

  make_norm_join_cols <- function(df) {
    df %>%
      dplyr::mutate(
        .j_pf    = stringr::str_to_lower(stringr::str_squish(.data[["PF_Category"]])),
        .j_itype = stringr::str_to_lower(stringr::str_squish(.data[["Intervention_Type"]])),
        .j_dis   = stringr::str_to_lower(stringr::str_squish(.data[["Disorder"]])),
        .j_pop   = stringr::str_to_lower(stringr::str_squish(.data[["Population"]])),
        .j_sev   = stringr::str_to_lower(stringr::str_squish(.data[["Severity"]]))
      )
  }

  join_keys_chr <- c(".j_pf", ".j_itype", ".j_dis", ".j_pop", ".j_sev")

  menu_keyed_tb <- make_norm_join_cols(base_menu_tb)
  nom_keyed_tb  <- make_norm_join_cols(nom_dist_tb) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(join_keys_chr)), .keep_all = TRUE)

  nom_payload_tb <- nom_keyed_tb %>%
    dplyr::select(dplyr::all_of(join_keys_chr), "Nom_Total", "Nom_Interventions")

  merged_existing_tb <- menu_keyed_tb %>%
    dplyr::left_join(nom_payload_tb, by = join_keys_chr) %>%
    dplyr::mutate(
      .nom_n    = dplyr::coalesce(.data[["Nom_Total"]], 0L),
      Nominated = dplyr::case_when(
        .data[[".nom_n"]] == 1L ~ "Yes",
        .data[[".nom_n"]] > 1L  ~ sprintf("Yes (%d)", .data[[".nom_n"]]),
        TRUE                    ~ .data[["Nominated"]]
      ),
      Specific_Interventions = dplyr::case_when(
        .data[[".nom_n"]] > 0L & !is.na(.data[["Specific_Interventions"]]) & .data[["Specific_Interventions"]] != "\u2014" ~
          paste(.data[["Specific_Interventions"]], .data[["Nom_Interventions"]], sep = " || "),
        .data[[".nom_n"]] > 0L ~ .data[["Nom_Interventions"]],
        TRUE                   ~ .data[["Specific_Interventions"]]
      )
    ) %>%
    dplyr::select(-dplyr::all_of(c(join_keys_chr, "Nom_Total", ".nom_n", "Nom_Interventions")))

  nom_only_tb <- nom_keyed_tb %>%
    dplyr::anti_join(menu_keyed_tb, by = join_keys_chr) %>%
    dplyr::transmute(
      PF_Category            = .data[["PF_Category"]],
      Intervention_Type      = .data[["Intervention_Type"]],
      Intervention           = "Unspecified",
      Disorder               = .data[["Disorder"]],
      Severity               = .data[["Severity"]],
      Population             = .data[["Population"]],
      Aus_Papers             = 0L,
      Aus_Total              = 0L,
      Aus_CE_N               = 0L,
      Aus_Not_CE_N           = 0L,
      Aus_Unc_N              = 0L,
      Intl_Papers            = 0L,
      Intl_Total             = 0L,
      Intl_CE_N              = 0L,
      Intl_Not_CE_N          = 0L,
      Intl_Unc_N             = 0L,
      Nominated              = dplyr::if_else(.data[["Nom_Total"]] == 1L, "Yes", sprintf("Yes (%d)", .data[["Nom_Total"]])),
      Specific_Interventions = dplyr::coalesce(.data[["Nom_Interventions"]], "\u2014"),
      Aus_Already_Assessed   = FALSE,
      Aus_CE_Str             = "\u2014",
      Aus_Not_CE_Str         = "\u2014",
      Aus_Unc_Str            = "\u2014",
      Intl_CE_Str            = "\u2014",
      Intl_Not_CE_Str        = "\u2014",
      Intl_Unc_Str           = "\u2014",
      Eff_Total              = 0L,
      Effective_Overall      = "\u2014",
      Variation_Features     = "\u2014",
      Evidence_Sources       = "\u2014",
      In_CE_Dataset          = FALSE
    )

  combined_tb <- dplyr::bind_rows(merged_existing_tb, nom_only_tb) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )

  matched_existing_n <- menu_keyed_tb %>%
    dplyr::semi_join(nom_keyed_tb, by = join_keys_chr) %>%
    nrow()

  attr(combined_tb, "unique_aus_total")  <- attr(base_menu_tb, "unique_aus_total")
  attr(combined_tb, "unique_intl_total") <- attr(base_menu_tb, "unique_intl_total")
  attr(combined_tb, "expanded_pf_cats")  <- attr(base_menu_tb, "expanded_pf_cats")
  attr(combined_tb, "unique_eff_total")  <- attr(base_menu_tb, "unique_eff_total")
  attr(combined_tb, "unique_nom_total")  <- nrow(nom_tb)

  cat(sprintf(
    "\n=== Integrated Menu + Nominations Summary ===\nExisting strata matched to nominations: %d\nNomination-only strata added (missing CE & effectiveness): %d\nTotal integrated menu rows: %d\n",
    matched_existing_n,
    nrow(nom_only_tb),
    nrow(combined_tb)
  ))

  combined_tb
}

#' Prepend a Prefix String Unless Already Present
#'
#' @param extracted_chr Scalar character string to prefix.
#' @param prefix_chr Scalar prefix string to prepend.
#'
#' @return Scalar character string with `prefix_chr` prepended if not already
#'   present at the start of `extracted_chr`.
#' @export
add_prefix_text <- function(extracted_chr, prefix_chr) {
  if (is.na(extracted_chr) || extracted_chr == "") {
    return(extracted_chr)
  }

  if (is.na(prefix_chr)) {
    return(extracted_chr)
  }

  if (stringr::str_starts(extracted_chr, stringr::fixed(prefix_chr))) {
    return(extracted_chr)
  }

  stringr::str_squish(paste(prefix_chr, extracted_chr))
}

#' Attach Study Classification Metadata Using Intervention Token Similarity
#'
#' Joins `class_meta_tb` onto `data_tb` by `Paper_id`, scores candidate matches
#' using substring and token overlap between `Final_Intervention` and cleaned
#' classification interventions, collapses tied best-scoring classification
#' attributes with `" | "`, and backfills missing `Country` values when
#' `Class_Country` is available.
#'
#' @param data_tb Data frame or tibble of evaluation rows containing `Paper_id`.
#' @param class_meta_tb Study classification metadata tibble (or `NULL`).
#'
#' @return `data_tb` with matched `Class_*` metadata columns attached.
#' @export
add_study_classifications <- function(data_tb, class_meta_tb) {
  stopifnot(is.data.frame(data_tb))
  if (is.null(class_meta_tb) || nrow(class_meta_tb) == 0L) {
    return(data_tb)
  }

  meta_clean_tb <- make_clean_class_meta_tb(class_meta_tb)

  base_tb <- data_tb %>%
    dplyr::mutate(
      Paper_id     = stringr::str_trim(as.character(get_vec_typed(., "Paper_id", "character"))),
      .row_uid_int = dplyr::row_number(),
      .inter_clean = make_clean_inter_txt(get_vec_typed(., "Final_Intervention", "character"))
    )

  joined_tb <- dplyr::left_join(
    base_tb,
    meta_clean_tb,
    by           = "Paper_id",
    suffix       = c("", "_class"),
    relationship = "many-to-many"
  )

  inter_base_chr  <- get_vec_typed(joined_tb, ".inter_clean", "character")
  inter_class_chr <- get_vec_typed(joined_tb, ".inter_clean_class", "character")

  tok_x_ls <- get_inter_tokens(inter_base_chr)
  tok_y_ls <- get_inter_tokens(inter_class_chr)

  overlap_dbl <- purrr::map2_dbl(tok_x_ls, tok_y_ls, function(x_vec, y_vec) {
    if (length(x_vec) == 0L || length(y_vec) == 0L) return(0)
    length(intersect(x_vec, y_vec)) / min(length(x_vec), length(y_vec))
  })

  scored_tb <- joined_tb %>%
    dplyr::mutate(
      .inter_base_chk  = inter_base_chr,
      .inter_class_chk = inter_class_chr,
      .tok_overlap     = overlap_dbl,
      .match_score = dplyr::case_when(
        is.na(.data$Class_PF_Category) ~ 0,
        nzchar(.data$.inter_base_chk) & nzchar(.data$.inter_class_chk) &
          (stringr::str_detect(.data$.inter_class_chk, stringr::fixed(.data$.inter_base_chk)) |
             stringr::str_detect(.data$.inter_base_chk, stringr::fixed(.data$.inter_class_chk))) ~ 10 + .data$.tok_overlap,
        .data$.tok_overlap >= 0.5 ~ 5 + .data$.tok_overlap,
        TRUE ~ 1 + .data$.tok_overlap
      )
    ) %>%
    dplyr::group_by(.data$.row_uid_int) %>%
    dplyr::mutate(.best_score = max(.data$.match_score, na.rm = TRUE)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(.data$.match_score == .data$.best_score)

  meta_cols_chr <- intersect(
    c(
      "Class_PF_Category", "Class_SPT_Code", "Class_Format_A",
      "Class_Format_B", "Class_Deliverer", "Class_Comparator",
      "Class_Pop_Age_Code", "Class_Pop_Other_Code",
      "Class_Severity_Code", "Class_Disorder_Code",
      "Class_Population", "Class_Flag"
    ),
    names(scored_tb)
  )

  orig_cols_chr <- names(base_tb)[!names(base_tb) %in% c(".row_uid_int", ".inter_clean")]

  collapsed_tb <- scored_tb %>%
    dplyr::group_by(.data$.row_uid_int) %>%
    dplyr::summarise(
      dplyr::across(dplyr::all_of(orig_cols_chr), ~ dplyr::first(.x)),
      dplyr::across(
        dplyr::all_of(meta_cols_chr),
        ~ {
          vals_chr <- unique(stats::na.omit(as.character(.x)))
          vals_chr <- vals_chr[nzchar(vals_chr)]
          if (length(vals_chr) == 0L) NA_character_ else paste(vals_chr, collapse = " | ")
        }
      ),
      .groups = "drop"
    ) %>%
    dplyr::arrange(.data$.row_uid_int) %>%
    dplyr::select(-dplyr::any_of(".row_uid_int"))

  if ("Country" %in% names(collapsed_tb) && "Class_Country" %in% names(scored_tb)) {
    country_fill_chr <- scored_tb %>%
      dplyr::group_by(.data$.row_uid_int) %>%
      dplyr::summarise(.c = dplyr::first(stats::na.omit(as.character(.data$Class_Country))), .groups = "drop") %>%
      dplyr::arrange(.data$.row_uid_int) %>%
      dplyr::pull(".c")
    if (length(country_fill_chr) == nrow(collapsed_tb)) {
      collapsed_tb$Country <- dplyr::coalesce(as.character(collapsed_tb$Country), country_fill_chr)
    }
  }

  collapsed_tb[, !duplicated(names(collapsed_tb)), drop = FALSE]
}
