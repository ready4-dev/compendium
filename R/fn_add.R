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

  sec_a_chr <- make_sec_a_ce_chr(
    work_tb                    = work_tb,
    t_low_aud_1L_dbl           = t_low_aud_1L_dbl,
    t_high_aud_1L_dbl          = t_high_aud_1L_dbl,
    prob_cut_1L_dbl            = prob_cut_1L_dbl,
    intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl
  )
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

#' Add reviewer-vs-algorithm conflict flags with allowable-set and Marginally CE controls
#'
#' @param tb Cohort tibble already processed by `add_official_ce_qa_tb()`.
#' @param algo_verdict_col_1L_chr Either `"CE_Algo_Fixed"` (default) or `"CE_Classification_Algo"`.
#' @param marginal_ce_policy_1L_chr `"strict"` treats `CE` vs `Marginally CE` (including
#'   reviewer `CE` against `"Marginally CE; Uncertain"`) as an active conflict;
#'   `"compatible"` treats `CE` and `Marginally CE` as equivalent for conflict checks.
#' @return `tb` with reviewer, algorithm, allowable-set, and conflict flag columns added.
#' @export
add_ce_conflict_flags_tb <- function(
    tb,
    algo_verdict_col_1L_chr   = c("CE_Algo_Fixed", "CE_Classification_Algo"),
    marginal_ce_policy_1L_chr = c("strict", "compatible")
) {
  algo_verdict_col_1L_chr   <- match.arg(algo_verdict_col_1L_chr)
  marginal_ce_policy_1L_chr <- match.arg(marginal_ce_policy_1L_chr)

  if (!algo_verdict_col_1L_chr %in% names(tb)) {
    stop("Column `", algo_verdict_col_1L_chr, "` not found. Run `add_official_ce_qa_tb()` first.", call. = FALSE)
  }

  rev_raw_chr   <- as.character(tb[["CE_Classification"]])
  algo_raw_chr  <- as.character(tb[[algo_verdict_col_1L_chr]])
  use_allow_lgl <- identical(algo_verdict_col_1L_chr, "CE_Algo_Fixed") && ("CE_Algo_Allowable" %in% names(tb))
  allow_raw_chr <- if (use_allow_lgl) as.character(tb[["CE_Algo_Allowable"]]) else rep(NA_character_, nrow(tb))

  rev_n_chr  <- transform_to_norm_ce_verdict_chr(rev_raw_chr)
  algo_n_chr <- transform_to_norm_ce_verdict_chr(algo_raw_chr)

  conflict_type_chr <- character(nrow(tb))
  active_lgl        <- logical(nrow(tb))

  for (i in seq_len(nrow(tb))) {
    rn_1L <- rev_n_chr[i]
    an_1L <- algo_n_chr[i]
    aw_1L <- allow_raw_chr[i]

    if (is.na(rn_1L) || is.na(an_1L)) {
      conflict_type_chr[i] <- "Missing / not scored"
      active_lgl[i]        <- FALSE
    } else if (identical(an_1L, "Judgement_Call") || identical(rn_1L, "Judgement_Call")) {
      conflict_type_chr[i] <- "Judgement call"
      active_lgl[i]        <- FALSE
    } else if (identical(rn_1L, an_1L)) {
      conflict_type_chr[i] <- "Agreed"
      active_lgl[i]        <- FALSE
    } else if (!is.na(aw_1L) && nzchar(trimws(aw_1L))) {
      allow_vec_chr <- unique(transform_to_norm_ce_verdict_chr(trimws(strsplit(aw_1L, ";", fixed = TRUE)[[1L]])))
      allow_vec_chr <- allow_vec_chr[!is.na(allow_vec_chr)]
      if (identical(marginal_ce_policy_1L_chr, "compatible") &&
          any(c("CE", "Marginally CE") %in% allow_vec_chr)) {
        allow_eff_chr <- unique(c(allow_vec_chr, "CE", "Marginally CE"))
      } else {
        allow_eff_chr <- allow_vec_chr
      }
      if (rn_1L %in% allow_eff_chr) {
        conflict_type_chr[i] <- if (rn_1L %in% allow_vec_chr) {
          "Within allowable set"
        } else {
          "Within allowable set (marginal compatible)"
        }
        active_lgl[i] <- FALSE
      } else {
        conflict_type_chr[i] <- "Outside constrained allowable set"
        active_lgl[i]        <- TRUE
      }
    } else if (identical(an_1L, "Uncertain")) {
      conflict_type_chr[i] <- "Algo Uncertain (unconstrained)"
      active_lgl[i]        <- FALSE
    } else if (all(c(rn_1L, an_1L) %in% c("CE", "Marginally CE"))) {
      if (identical(marginal_ce_policy_1L_chr, "compatible")) {
        conflict_type_chr[i] <- "Marginal boundary (compatible)"
        active_lgl[i]        <- FALSE
      } else {
        conflict_type_chr[i] <- "Marginal boundary (strict conflict)"
        active_lgl[i]        <- TRUE
      }
    } else if ((rn_1L %in% c("CE", "Marginally CE") && identical(an_1L, "Not CE")) ||
               (identical(rn_1L, "Not CE") && an_1L %in% c("CE", "Marginally CE"))) {
      conflict_type_chr[i] <- "Direct opposition"
      active_lgl[i]        <- TRUE
    } else if (identical(rn_1L, "Uncertain") && an_1L %in% c("CE", "Marginally CE", "Not CE")) {
      conflict_type_chr[i] <- "Reviewer Uncertain vs Definitive Algo"
      active_lgl[i]        <- TRUE
    } else {
      conflict_type_chr[i] <- "Other mismatch"
      active_lgl[i]        <- TRUE
    }
  }

  dplyr::mutate(
    tb,
    CE_Classification_Reviewer = rev_raw_chr,
    CE_Algo_Verdict_Used       = algo_raw_chr,
    CE_Algo_Allowable_Used     = allow_raw_chr,
    Conflict_Type              = conflict_type_chr,
    Active_Conflict_lgl        = active_lgl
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

#' Add optional snapshot triage annotations onto a reconciliation diff tibble
#' @param diff_tb Reconciliation `diff_tb` tibble from `make_manuscript_reconciliation_ls()`.
#' @param triage_tb Optional tibble requiring both `summary_row_idx` and `Study_ID`.
#' @return A tibble (`diff_tb`) with `Triage_Bucket` and `Owner` columns added (or `NULL` if `diff_tb` is not a data frame).
#' @export
add_manuscript_triage_tb <- function(diff_tb, triage_tb = NULL) {
  if (is.null(diff_tb) || !is.data.frame(diff_tb)) return(NULL)
  if (nrow(diff_tb) == 0L) {
    diff_tb[["Triage_Bucket"]] <- character(0L)
    diff_tb[["Owner"]]         <- character(0L)
    return(diff_tb)
  }

  if (is.null(triage_tb) || !is.data.frame(triage_tb) || nrow(triage_tb) == 0L) {
    diff_tb[["Triage_Bucket"]] <- rep("Unreviewed / new diff", nrow(diff_tb))
    diff_tb[["Owner"]]         <- rep("Pending review", nrow(diff_tb))
    return(diff_tb)
  }

  required_keys_chr <- c("summary_row_idx", "Study_ID")
  if (!all(required_keys_chr %in% names(triage_tb)) || !all(required_keys_chr %in% names(diff_tb))) {
    warning(
      "manuscript_triage_tb skipped: both `summary_row_idx` and `Study_ID` are required to prevent misattached notes.",
      call. = FALSE
    )
    diff_tb[["Triage_Bucket"]] <- rep("Triage skipped (missing Study_ID key)", nrow(diff_tb))
    diff_tb[["Owner"]]         <- rep("Pending review", nrow(diff_tb))
    return(diff_tb)
  }

  triage_clean_tb <- triage_tb |>
    dplyr::transmute(
      summary_row_idx = as.integer(.data[["summary_row_idx"]]),
      Study_ID        = as.character(.data[["Study_ID"]]),
      Triage_Bucket   = if ("Triage_Bucket" %in% names(triage_tb)) as.character(.data[["Triage_Bucket"]]) else "Annotated",
      Owner           = if ("Owner" %in% names(triage_tb)) as.character(.data[["Owner"]]) else "Pending review"
    ) |>
    dplyr::distinct(.data[["summary_row_idx"]], .data[["Study_ID"]], .keep_all = TRUE)

  diff_tb |>
    dplyr::mutate(
      summary_row_idx = as.integer(.data[["summary_row_idx"]]),
      Study_ID        = as.character(.data[["Study_ID"]])
    ) |>
    dplyr::left_join(triage_clean_tb, by = c("summary_row_idx", "Study_ID")) |>
    dplyr::mutate(
      Triage_Bucket = dplyr::coalesce(.data[["Triage_Bucket"]], "Unreviewed / new diff"),
      Owner         = dplyr::coalesce(.data[["Owner"]], "Pending review")
    )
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

#' Add automated CE verdict QA and plain-English reviewer explanations (fully parameterised)
#' @param tb Cohort tibble containing result text, parsed numeric, CI, and probability fields.
#' @param gt_high_not_ce_1L_lgl Logical; when `TRUE`, scores point estimates above `t_high_1L`
#'   as `Not CE` regardless of CI/probability (Table D Note 1).
#' @param t_low_1L Lower WTP threshold (default `64000`).
#' @param t_high_1L Upper WTP threshold (default `96000`).
#' @param prob_cut_1L Minimum CE probability threshold (default `0.60`).
#' @param currency_sym_1L_chr Currency prefix used in plain-English explanations (default `"A$"`).
#' @param roi_judgement_lbl_1L_chr Verdict string assigned to ROI/BCR > 1 without CI/probability.
#' @return `tb` with `CE_Algo_Fixed`, `CE_Why_Flagged`, `CE_Review_Status`, `Range_In_CI_lgl`, `Prob_Missed_lgl`.
#' @export
add_official_ce_qa_tb <- function(tb,
                                  gt_high_not_ce_1L_lgl    = FALSE,
                                  t_low_1L                 = 64000,
                                  t_high_1L                = 96000,
                                  prob_cut_1L              = 0.60,
                                  currency_sym_1L_chr      = paste0("A", intToUtf8(36L)),
                                  roi_judgement_lbl_1L_chr = "ROI > 1 (Judgement call)") {
  if (nrow(tb) == 0L) {
    return(dplyr::mutate(
      tb,
      CE_Algo_Fixed    = character(0L),
      CE_Why_Flagged   = character(0L),
      CE_Review_Status = character(0L),
      Range_In_CI_lgl  = logical(0L),
      Prob_Missed_lgl  = logical(0L)
    ))
  }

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
  inc_cost <- get_safe_col_num(tb, "Incremental_Cost")
  inc_out  <- get_safe_col_num(tb, "Incremental_Outcome")
  rev_v    <- trimws(get_safe_col_chr(tb, "CE_Code_Reviewer"))

  has_ci           <- !is.na(ce_lo) & !is.na(ce_hi)
  has_prob         <- !is.na(prob_ce)
  gt_high_flag_lgl <- rep(isTRUE(gt_high_not_ce_1L_lgl), nrow(tb))

  p_low_ge  <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_low_1L)
  p_low_lt  <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_low_1L)
  p_mid_ge  <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_high_1L)
  p_mid_lt  <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_high_1L)
  p_high_ge <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_high_1L)
  p_high_lt <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_high_1L)

  is_sw <- get_sw_quadrant_lgl(
    text_chr     = txt_raw,
    inc_cost_dbl = inc_cost,
    inc_out_dbl  = inc_out,
    sw_flag_lgl  = sw_col
  )
  is_nat_text <- grepl(
    "point\\s+improved|per\\s+case|responder|perceived\\s+recovery|day\\s+worked|\\bcwly\\b|symptom|remission|episode|avoided|prevented|hospital[- ]?free|relapse|abstinen",
    txt_low
  )
  is_util_col <- out_u %in% c("QALY", "QALYS", "DALY", "DALYS", "HALY", "HALYS", "HLY", "HLYS", "QALE")
  is_util_txt <- grepl("\\bqalys?\\b|\\bdalys?\\b", txt_low) & !is_nat_text
  is_util     <- is_util_col | is_util_txt

  txt_dom_scan  <- transform_dom_status_scan_chr(txt_raw)
  is_active_dom <- get_active_dom_lgl(txt_raw)
  has_dom_tok   <- grepl("\\bdominant\\b", txt_dom_scan, perl = TRUE)
  has_cs_tok    <- grepl(
    "\\bcost[- ]?saving\\b(?!\\s+(?:from|of|to)\\b|[^.;\\n]{0,40}:\\s*[-+\u2212]?\\s*(?:aud\\$|a\\$|usd\\$|\\$))",
    txt_dom_scan,
    perl = TRUE
  )
  is_dom_pos <- (is_active_dom |
                   ce_stat == "dominant" |
                   ((has_dom_tok | has_cs_tok) &
                      !grepl("not\\s+cost[- ]?saving|\\bdominated\\b|sav(?:e|ed|ing)\\s+per\\s+(?:qaly|daly)\\s+(?:loss|lost)", txt_dom_scan, perl = TRUE))) &
    !is_sw
  is_dom_neg <- !is_active_dom &
    (ce_stat == "dominated" | grepl("\\bdominated\\b", txt_dom_scan, perl = TRUE)) &
    !is_sw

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
    is_nb ~ "Uncertain",
    is_ratio & !is.na(roi_val) & roi_val > 1 & !has_ci & !has_prob ~ roi_judgement_lbl_1L_chr,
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
      gt_high_flag_lgl ~ "Not CE",
      p_high_lt ~ "Not CE",
      p_high_ge ~ "Uncertain",
      has_ci & ce_lo > t_high_1L ~ "Not CE",
      !has_ci & !p_high_ge & !p_high_lt ~ "Not CE",
      TRUE ~ "Uncertain"
    ),
    TRUE ~ NA_character_
  )

  low_lbl_1L  <- paste0(currency_sym_1L_chr, transform_fmt_amt_chr(t_low_1L))
  high_lbl_1L <- paste0(currency_sym_1L_chr, transform_fmt_amt_chr(t_high_1L))
  zero_lbl_1L <- paste0(currency_sym_1L_chr, "0")

  ci_txt   <- ifelse(has_ci, paste0("95% CI [", currency_sym_1L_chr, transform_fmt_amt_chr(ce_lo), " to ", currency_sym_1L_chr, transform_fmt_amt_chr(ce_hi), "]"), "")
  prob_txt <- ifelse(has_prob, paste0("CE probability ", round(100 * prob_ce), "%", ifelse(!is.na(prob_wtp), paste0(" at ", currency_sym_1L_chr, transform_fmt_amt_chr(prob_wtp)), "")), "")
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
    !is_sw & is_util & (is_dom_pos | (!is.na(ce_val) & ce_val < t_low_1L)) & !has_ci & !has_prob ~ "CE; Uncertain",
    !is_sw & is_util & !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L & !has_ci & !has_prob ~ "Marginally CE; Uncertain",
    TRUE ~ NA_character_
  )
  in_allow <- if (length(rev_v) == 0L || length(allow_chr) == 0L) {
    logical(0L)
  } else {
    as.logical(mapply(function(r, a) {
      if (is.na(r) || is.na(a)) return(FALSE)
      r %in% trimws(strsplit(a, ";", fixed = TRUE)[[1L]])
    }, rev_v, allow_chr, USE.NAMES = FALSE))
  }

  status_chr <- dplyr::case_when(
    is.na(rev_v) | !nzchar(rev_v) | is_not_rep | is.na(off_chr) ~ "Not scored (missing / not reported)",
    is_ratio & off_chr == roi_judgement_lbl_1L_chr ~ "ROI > 1 (judgement call)",
    !is_util & is_nat_text & off_chr == "Uncertain" ~ "Natural-unit result (judgement call)",
    !is_util & !is_nat_text & off_chr == "Uncertain" ~ "Action: Confirm outcome unit",
    !is_nb & is_util & !is_dom_pos & !is_dom_neg & !is_sw & !is.na(ce_val) & ce_val < 0 ~ "Action: Check negative ICER sign",
    rev_v == off_chr ~ "Agreed",
    in_allow ~ "Verify in paper (no CI extracted)",
    TRUE ~ "Action: Check disagreement"
  )

  why_base <- dplyr::case_when(
    is_sw & !is.na(ce_val) ~ paste0("Less costly & less effective (south-west quadrant): saving per QALY lost (", currency_sym_1L_chr, transform_fmt_amt_chr(abs(ce_val)), ") compared against ", low_lbl_1L, " -> ", off_chr, "."),
    is_sw ~ "Less costly & less effective (south-west quadrant), but no numeric saving per QALY/DALY lost was extracted.",
    is_not_rep ~ "Result entered as 'Not reported' or has no numeric value.",
    is.na(off_chr) ~ "Insufficient numeric details extracted to apply automated CE rules.",
    status_chr == "Agreed" ~ paste0("Reviewer and rules agree (", off_chr, "; ", ev_txt, ")."),
    is_nb & !is.na(ce_val) & !has_ci & !has_prob ~ paste0(
      "Net benefit is ",
      dplyr::case_when(ce_val > 0 ~ "positive", ce_val < 0 ~ "negative", TRUE ~ "zero"),
      " with no 95% CI extracted (rules default to Uncertain). Confirm in paper whether the CI crosses ", zero_lbl_1L, "."
    ),
    is_nb ~ paste0("Net benefit with ", ev_txt, " -> rules assign ", off_chr, "."),
    is_ratio & off_chr == roi_judgement_lbl_1L_chr ~
      "ROI / BCR > 1 with no uncertainty interval — protocol asks reviewers to read the paper and make a judgement call.",
    is_ratio ~ paste0("ROI / BCR (", transform_fmt_amt_chr(roi_val), ") with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is_util & is_nat_text ~ "Clinical / natural-unit outcome (not QALY/DALY) and not Dominant/Dominated — protocol marks Uncertain pending reviewer judgement.",
    !is_util & !is_nat_text ~ "Outcome unit (e.g., QALY vs. clinical scale) was not detected in this row — confirm what unit the ICER uses.",
    !is_nb & is_util & !is_dom_pos & !is_dom_neg & !is_sw & !is.na(ce_val) & ce_val < 0 ~
      "Negative ICER without 'Dominant' or 'saving per QALY loss' wording — confirm in paper whether it is cost-saving (better) or dominated (worse).",
    is_sw ~ paste0("Less costly & less effective (south-west quadrant): saving per QALY lost (", currency_sym_1L_chr, transform_fmt_amt_chr(abs(ce_val)), ") compared against ", low_lbl_1L, " -> ", off_chr, "."),
    is_dom_neg ~ "Dominated (higher cost, worse outcomes) -> rules assign Not CE.",
    is_dom_pos & !has_ci & !has_prob ~ "Dominant / cost-saving, but no 95% CI or probability was extracted (rules default to Uncertain). Confirm uncertainty in paper.",
    is_dom_pos ~ paste0("Dominant / cost-saving with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val < t_low_1L & !has_ci & !has_prob ~
      paste0("Point estimate (", currency_sym_1L_chr, transform_fmt_amt_chr(ce_val), ") is below ", low_lbl_1L, ", but no 95% CI or probability was extracted (rules default to Uncertain). Confirm uncertainty in paper."),
    !is.na(ce_val) & ce_val < t_low_1L ~
      paste0("Point estimate (", currency_sym_1L_chr, transform_fmt_amt_chr(ce_val), ") is below ", low_lbl_1L, " with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L & !has_ci & !has_prob ~
      paste0("Point estimate (", currency_sym_1L_chr, transform_fmt_amt_chr(ce_val), ") is between ", low_lbl_1L, " and ", high_lbl_1L, ", with no 95% CI/probability extracted -> rules default to Uncertain."),
    !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L ~
      paste0("Point estimate (", currency_sym_1L_chr, transform_fmt_amt_chr(ce_val), ") is between ", low_lbl_1L, " and ", high_lbl_1L, " with ", ev_txt, " -> rules assign ", off_chr, "."),
    !is.na(ce_val) & ce_val > t_high_1L & gt_high_flag_lgl ~
      paste0("Point estimate (", currency_sym_1L_chr, transform_fmt_amt_chr(ce_val), ") exceeds ", high_lbl_1L, "/QALY -> rules assign Not CE under the upper-threshold rule."),
    !is.na(ce_val) & ce_val > t_high_1L ~
      paste0("Point estimate (", currency_sym_1L_chr, transform_fmt_amt_chr(ce_val), ") exceeds ", high_lbl_1L, "/QALY with ", ev_txt, " -> rules assign ", off_chr, "."),
    TRUE ~ paste0("Rules assign ", off_chr, " (", ev_txt, ").")
  )

  warn_add <- paste0(
    ifelse(range_in_ci_lgl, " [Check: a range ('X to Y') was read as a 95% CI — confirm in paper.]", ""),
    ifelse(prob_missed_lgl, " [Check: summary text mentions a probability that was not picked up automatically.]", "")
  )

  dplyr::mutate(
    tb,
    CE_Algo_Fixed     = off_chr,
    CE_Algo_Allowable = allow_chr,
    CE_Why_Flagged    = paste0(why_base, warn_add),
    CE_Review_Status  = status_chr,
    Range_In_CI_lgl   = range_in_ci_lgl,
    Prob_Missed_lgl   = prob_missed_lgl
  )
}

#' Helper: conditionally append named priority-subset column when configured
#' @param out_tb Formatted output tibble.
#' @param src_tb Matching source tibble containing `In_Prio_Subset_Lbl`.
#' @param prio_subset_lbl_1L_chr Optional display column name (`NULL` omits the column).
#' @return Tibble with optional column appended before `Record_Tier_Key` (if present).
#' @keywords internal
add_optional_prio_col_tb <- function(out_tb, src_tb, prio_subset_lbl_1L_chr = NULL) {
  if (is.null(prio_subset_lbl_1L_chr) || !nzchar(trimws(prio_subset_lbl_1L_chr))) return(out_tb)
  if (!("In_Prio_Subset_Lbl" %in% names(src_tb)) || all(is.na(src_tb[["In_Prio_Subset_Lbl"]]))) return(out_tb)
  out_tb[[prio_subset_lbl_1L_chr]] <- src_tb[["In_Prio_Subset_Lbl"]]
  if ("Record_Tier_Key" %in% names(out_tb)) {
    cols_ord <- c(setdiff(names(out_tb), "Record_Tier_Key"), "Record_Tier_Key")
    out_tb <- dplyr::select(out_tb, dplyr::all_of(cols_ord))
  }
  out_tb
}

#' Canonicalize PF_Category (merging casing variants) and attach parent chapters
add_pf_parent_hierarchy_tb <- function(
    tb,
    parent_map_tb = make_pf_parent_map_tb(),
    drop_excluded_1L_lgl = TRUE
) {
  stopifnot("PF_Category" %in% names(tb))

  join_tb <- parent_map_tb %>%
    dplyr::select(
      "PF_Category_Key",
      .PF_Category_Canon = "PF_Category",
      "PF_Parent_Category",
      "Parent_Order",
      "Include_In_Menu"
    )

  out_tb <- tb %>%
    dplyr::select(-dplyr::any_of(c("PF_Parent_Category", "Parent_Order", "Include_In_Menu"))) %>%
    dplyr::mutate(
      PF_Category_Key = stringr::str_to_lower(stringr::str_squish(as.character(.data[["PF_Category"]])))
    ) %>%
    dplyr::left_join(join_tb, by = "PF_Category_Key")

  unmapped_chr <- sort(unique(out_tb[["PF_Category"]][is.na(out_tb[["PF_Parent_Category"]])]))
  if (length(unmapped_chr) > 0L) {
    warning(
      "Unmapped PF_Category value(s) routed to 'OTHER': ",
      paste(unmapped_chr, collapse = "; "),
      call. = FALSE
    )
  }

  out_tb <- out_tb %>%
    dplyr::mutate(
      PF_Category = dplyr::coalesce(.data[[".PF_Category_Canon"]], stringr::str_squish(as.character(.data[["PF_Category"]]))),
      PF_Parent_Category = dplyr::coalesce(.data[["PF_Parent_Category"]], "OTHER"),
      Parent_Order = dplyr::coalesce(.data[["Parent_Order"]], 5L),
      Include_In_Menu = dplyr::coalesce(.data[["Include_In_Menu"]], TRUE)
    ) %>%
    dplyr::select(-dplyr::any_of(c("PF_Category_Key", ".PF_Category_Canon")))

  excluded_chr <- character(0)
  if (isTRUE(drop_excluded_1L_lgl)) {
    excluded_chr <- sort(unique(out_tb[["PF_Category"]][!out_tb[["Include_In_Menu"]]]))
    out_tb <- dplyr::filter(out_tb, .data[["Include_In_Menu"]])
  }
  attr(out_tb, "excluded_pf_cats") <- excluded_chr
  out_tb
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

#' Add 4-tier record-set flags, configurable scope exclusions, and dropped-result counts
#' @param tb Cohort tibble (typically `tagged_tb` from `make_ee_type_filter_ls()`).
#' @param persp_priority_chr Perspective priority permutation (default `c("Societal", "Healthcare", "Payer")`).
#' @param exclude_arm_fn Optional predicate function taking an intervention character vector and returning
#'   a logical vector (`TRUE` = exclude from analytical tiers; default `calculate_med_only_arm_lgl`; pass `NULL` to disable).
#' @param exclude_reason_1L_chr Plain-English audit label for rows excluded by `exclude_arm_fn`.
#' @return `tb` augmented with `Is_Excluded_Interv_lgl`, `In_Interv_1perInt_lgl`,
#'   `In_Primary_1perComp_lgl`, `In_Priority_Set_lgl`, `N_Dropped_Tier0_int`,
#'   `N_Dropped_Tier1_int`, `N_Dropped_Tier2_int`, `Drop_Reason_Tier0`,
#'   `Interv_View_Lbl`, `Primary_View_Lbl`, `Priority_View_Lbl`, and `Record_Tier_Key`.
#' @export
add_record_tier_flags_tb <- function(tb,
                                     persp_priority_chr    = c("Societal", "Healthcare", "Payer"),
                                     exclude_arm_fn        = calculate_med_only_arm_lgl,
                                     exclude_reason_1L_chr = "Excluded: medication-only intervention (out of scope)") {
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

  is_excl_iv <- if (is.function(exclude_arm_fn)) dplyr::coalesce(as.logical(exclude_arm_fn(iv_raw)), FALSE) else rep(FALSE, nrow(tb))
  is_med_cp  <- if (is.function(exclude_arm_fn)) dplyr::coalesce(as.logical(exclude_arm_fn(cp_raw)), FALSE) else calculate_med_only_arm_lgl(cp_raw)

  txt_raw_chr  <- dplyr::coalesce(get_safe_col_chr(tb, "Final_Result_Text"), "")
  inc_cost_dbl <- get_safe_col_num(tb, "Incremental_Cost")
  inc_out_dbl  <- get_safe_col_num(tb, "Incremental_Outcome")
  sw_col_lgl   <- if ("SW_Quadrant" %in% names(tb)) dplyr::coalesce(as.logical(tb[["SW_Quadrant"]]), FALSE) else rep(FALSE, nrow(tb))

  is_active_dom <- get_active_dom_lgl(txt_raw_chr)
  is_sw         <- get_sw_quadrant_lgl(
    text_chr     = txt_raw_chr,
    inc_cost_dbl = inc_cost_dbl,
    inc_out_dbl  = inc_out_dbl,
    sw_flag_lgl  = sw_col_lgl
  )
  is_dom_pos    <- is_active_dom | ce_stat == "dominant" |
    (grepl("\\bdominant\\b|cost[- ]?saving", txt_low) &
       !grepl("not\\s+cost[- ]?saving|\\bdominated\\b|sav(?:e|ed|ing)\\s+per\\s+(?:qaly|daly)\\s+(?:loss|lost)", txt_low))
  is_dom_neg    <- !is_active_dom & (ce_stat == "dominated" | grepl("\\bdominated\\b", txt_low))
  is_dom_any    <- is_dom_pos | is_dom_neg | is_sw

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
  ee_rank        <- match(ee_class, c("CUA", "CBA", "ROI", "CEA", "ICER_UNK", "OTHER", "NOT_REPORTED"), nomatch = 6L)
  hor_yrs        <- calculate_horizon_yrs_dbl(hor_raw)
  persp_rank     <- calculate_persp_rank_int(persp_raw, persp_priority_chr = persp_priority_chr)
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

  is_tau_cp <- grepl(
    "^(tau(-o)?|uc|sau|cau|usual\\s+care|standard\\s+care|treatment\\s+as\\s+usual|care\\s+as\\s+usual|routine\\s+(care|case[- ]?finding|practice)|service\\s+as\\s+usual)\\z",
    cp_base,
    perl = TRUE
  )
  is_notx_cp <- grepl(
    "^(wlc|wl|wait[- ]?list(\\s+control)?|waiting\\s+list(\\s+control)?|no\\s+.*|do\\s+nothing|placebo|minimal\\s+.*|attention\\s+control|ac|he|health\\s+education|forum|activity\\s+group|unsupported\\s+digital\\s+control|supported\\s+digital\\s+control)\\z",
    cp_base,
    perl = TRUE
  )
  is_combo_cp <- grepl("\\+|\\band\\b|\\bplus\\b|\\bcombined\\b", cp_base)

  pid_key_chr <- sub("\\.0\\z", "", trimws(dplyr::coalesce(pid_chr, "<NA>")), perl = TRUE)
  srow_chr    <- trimws(dplyr::coalesce(get_safe_col_chr(tb, ".summary_row_id"), ""))
  mode_chr    <- trimws(dplyr::coalesce(get_safe_col_chr(tb, "Evaluation_Assembly_Mode"), ""))

  # W2-A: Metadata_Linkage umbrella row sharing (Paper_id, .summary_row_id) with Explicit_* row
  row_key_chr   <- paste(pid_key_chr, srow_chr, sep = "||")
  is_expl_lgl   <- mode_chr %in% c("Explicit_Comparison", "Explicit_Intervention")
  expl_keys_chr <- unique(row_key_chr[is_expl_lgl & nzchar(srow_chr)])
  is_w2_umbrella_lgl <- mode_chr == "Metadata_Linkage" & nzchar(srow_chr) & (row_key_chr %in% expl_keys_chr)

  # W2-B: Leading-preposition malformed fragment intervention label
  frag_iv_pat_1L_chr <- "^(?:of|for|vs\\.?|versus|and|or|with|to|in|at|by|from|on)\\s+"
  is_w2_fragment_lgl <- grepl(frag_iv_pat_1L_chr, tolower(trimws(dplyr::coalesce(iv_raw, ""))), perl = TRUE)

  # W2-C: Tight null / reference-arm-as-intervention whitelist (preserves "No tailored feedback")
  ref_iv_pat_1L_chr <- paste0(
    "^(?:tau(?:-o)?|uc|sau|cau|usual\\s+care|standard\\s+care|treatment\\s+as\\s+usual|",
    "care\\s+as\\s+usual|service\\s+as\\s+usual|routine\\s+(?:care|practice)|",
    "no\\s+(?:treatment|tx|intervention|care|therapy|active\\s+treatment)|",
    "do\\s+nothing|placebo|wlc|wl|wait[- ]?list(?:\\s+control)?|waiting\\s+list(?:\\s+control)?)\\z"
  )
  is_w2_ref_iv_lgl   <- grepl(ref_iv_pat_1L_chr, iv_base, perl = TRUE)
  is_w2_artifact_lgl <- is_w2_umbrella_lgl | is_w2_fragment_lgl | is_w2_ref_iv_lgl
  is_tier_excl_lgl   <- is_excl_iv | is_w2_artifact_lgl

  # Exclude import artifacts from active-arm lookup so they cannot trigger H2H labels
  active_iv_keep_lgl <- !is_w2_artifact_lgl
  study_ivs_ls <- split(iv_base[active_iv_keep_lgl], pid_key_chr[active_iv_keep_lgl])
  cp_is_active_lgl <- mapply(function(pid, cb) {
    peers <- study_ivs_ls[[pid]]
    nzchar(cb) && !is.null(peers) && cb %in% peers
  }, pid_key_chr, cp_base, USE.NAMES = FALSE)
  cp_is_h2h_lgl <- cp_is_active_lgl & !is_tau_cp

  # W2-D: Abbreviated H2H arm whose word-prefix matches a non-combo, non-H2H peer in the same study
  non_h2h_peer_lgl    <- !is_tier_excl_lgl & !is_not_rep & !cp_is_h2h_lgl
  non_h2h_peer_ivs_ls <- split(iv_base[non_h2h_peer_lgl], pid_key_chr[non_h2h_peer_lgl])
  is_w2_h2h_abbrev_lgl <- vapply(seq_len(nrow(tb)), function(i) {
    if (!cp_is_h2h_lgl[i] || is_tier_excl_lgl[i]) return(FALSE)
    ib <- iv_base[i]
    if (!nzchar(ib)) return(FALSE)
    peers <- non_h2h_peer_ivs_ls[[pid_key_chr[i]]]
    if (is.null(peers) || length(peers) == 0L) return(FALSE)
    pfx_1L <- paste0(ib, " ")
    hit_chr <- peers[startsWith(peers, pfx_1L)]
    if (length(hit_chr) == 0L) return(FALSE)
    tail_chr <- substring(hit_chr, nchar(pfx_1L) + 1L)
    any(!grepl("^(?:\\+|&|/|and\\b|plus\\b|with\\b|combined\\b|followed\\s+by\\b)", tail_chr, perl = TRUE))
  }, logical(1L))

  comp_rank <- dplyr::case_when(
    is_tau_cp                                 ~ 1L,
    !cp_is_h2h_lgl & is_notx_cp               ~ 2L,
    !cp_is_h2h_lgl & !is_combo_cp & is_med_cp ~ 3L,
    !cp_is_h2h_lgl & !is_combo_cp             ~ 4L,
    !cp_is_h2h_lgl & is_combo_cp              ~ 5L,
    cp_is_h2h_lgl  & !is_combo_cp             ~ 6L,
    TRUE                                      ~ 7L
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
    .is_excl_iv       = is_excl_iv,
    .is_w2_umbrella   = is_w2_umbrella_lgl,
    .is_w2_fragment   = is_w2_fragment_lgl,
    .is_w2_ref_iv     = is_w2_ref_iv_lgl,
    .is_tier_excl     = is_tier_excl_lgl,
    .is_w2_h2h_abbrev = is_w2_h2h_abbrev_lgl,
    .is_icer          = is_icer,
    .is_nb_cba        = is_inmb_cba,
    .is_not_rep       = is_not_rep,
    .is_combo_cp      = is_combo_cp,
    .cp_is_h2h        = cp_is_h2h_lgl,
    .comp_rank        = comp_rank,
    .hor_yrs          = hor_yrs,
    .persp_rank       = persp_rank,
    .persp_sub_rank   = persp_sub_rank,
    .ee_rank          = ee_rank,
    .out_rank         = out_rank
  ) |>
    dplyr::group_by(.data[[".prio_key"]]) |>
    dplyr::mutate(
      .has_any_icer = any(.data[[".is_icer"]] & !.data[[".is_tier_excl"]]),
      .same_out_icer = vapply(seq_len(dplyr::n()), function(j) {
        if (!.data[[".is_nb_cba"]][j]) return(FALSE)
        oc <- .data[[".out_clean"]][j]
        if (!nzchar(oc)) return(.data[[".has_any_icer"]][j])
        any(.data[[".is_icer"]] & !.data[[".is_tier_excl"]] & (.data[[".out_clean"]] == oc | !nzchar(.data[[".out_clean"]])))
      }, logical(1L)),
      In_Priority_Set_lgl = !.data[[".is_tier_excl"]] & !(.data[[".is_nb_cba"]] & .data[[".same_out_icer"]]),
      N_Dropped_Tier2_int = as.integer(sum(!.data[["In_Priority_Set_lgl"]]))
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(.data[[".comp_key"]]) |>
    dplyr::arrange(
      .data[[".is_tier_excl"]],
      .data[[".is_not_rep"]],
      dplyr::desc(.data[[".hor_yrs"]]),
      .data[[".persp_rank"]],
      .data[[".persp_sub_rank"]],
      .data[[".ee_rank"]],
      .data[[".out_rank"]],
      dplyr::desc(.data[[".is_icer"]]),
      .data[[".row_ord"]],
      .by_group = TRUE
    ) |>
    dplyr::mutate(
      In_Primary_1perComp_lgl = !.data[[".is_tier_excl"]] & dplyr::row_number() == 1L,
      N_Dropped_Tier1_int     = as.integer(dplyr::n() - sum(.data[["In_Primary_1perComp_lgl"]]))
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(.data[[".intv_key"]]) |>
    dplyr::arrange(
      .data[[".is_tier_excl"]],
      .data[[".is_w2_h2h_abbrev"]],
      .data[[".is_not_rep"]],
      .data[[".comp_rank"]],
      dplyr::desc(.data[[".hor_yrs"]]),
      .data[[".persp_rank"]],
      .data[[".persp_sub_rank"]],
      .data[[".ee_rank"]],
      .data[[".out_rank"]],
      dplyr::desc(.data[[".is_icer"]]),
      .data[[".row_ord"]],
      .by_group = TRUE
    ) |>
    dplyr::mutate(
      .has_same_key_non_h2h = any(!.data[[".is_tier_excl"]] & !.data[[".is_not_rep"]] & !.data[[".cp_is_h2h"]]),
      In_Interv_1perInt_lgl = !.data[[".is_tier_excl"]] & !.data[[".is_w2_h2h_abbrev"]] & dplyr::row_number() == 1L,
      N_Dropped_Tier0_int   = as.integer(dplyr::n() - sum(.data[["In_Interv_1perInt_lgl"]])),
      .kept_cp_key          = dplyr::first(.data[[".cp_key"]]),
      .kept_comp_rank       = dplyr::first(.data[[".comp_rank"]]),
      Drop_Reason_Tier0     = dplyr::case_when(
        .data[[".is_excl_iv"]]                                                    ~ exclude_reason_1L_chr,
        .data[[".is_w2_umbrella"]]                                                ~ "Excluded: umbrella / overview row (has explicit arm rows)",
        .data[[".is_w2_fragment"]]                                                ~ "Excluded: malformed fragment label",
        .data[[".is_w2_ref_iv"]]                                                  ~ "Excluded: control / reference arm as intervention",
        .data[[".is_w2_h2h_abbrev"]] & !.data[[".has_same_key_non_h2h"]]          ~ "Dropped: active head-to-head comparator (abbreviated arm)",
        .data[["In_Interv_1perInt_lgl"]] & .data[[".cp_is_h2h"]]                  ~ "Kept (head-to-head comparator only)",
        .data[["In_Interv_1perInt_lgl"]]                                          ~ "Kept",
        .data[[".cp_key"]] == .data[[".kept_cp_key"]]                             ~ "Dropped: alternate horizon/perspective/metric (same comparator)",
        .data[[".cp_is_h2h"]]                                                     ~ "Dropped: active head-to-head comparator",
        .data[[".kept_comp_rank"]] == 1L & .data[[".comp_rank"]] > 1L             ~ "Dropped: secondary to TAU / Standard care",
        .data[[".kept_comp_rank"]] == 2L & .data[[".comp_rank"]] > 2L             ~ "Dropped: secondary to Waitlist / No treatment",
        .data[[".is_combo_cp"]]                                                   ~ "Dropped: more complex combination comparator",
        .data[[".kept_comp_rank"]] == 3L & .data[[".comp_rank"]] == 4L            ~ "Dropped: psychotherapy comparator vs. pharmacotherapy",
        TRUE                                                                      ~ "Dropped: secondary comparator (tier hierarchy)"
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data[[".row_ord"]])

  dplyr::mutate(
    tb,
    Is_Excluded_Interv_lgl  = tmp_tb[[".is_excl_iv"]],
    In_Interv_1perInt_lgl   = tmp_tb[["In_Interv_1perInt_lgl"]],
    In_Primary_1perComp_lgl = tmp_tb[["In_Primary_1perComp_lgl"]],
    In_Priority_Set_lgl     = tmp_tb[["In_Priority_Set_lgl"]],
    N_Dropped_Tier0_int     = tmp_tb[["N_Dropped_Tier0_int"]],
    N_Dropped_Tier1_int     = tmp_tb[["N_Dropped_Tier1_int"]],
    N_Dropped_Tier2_int     = tmp_tb[["N_Dropped_Tier2_int"]],
    Drop_Reason_Tier0       = tmp_tb[["Drop_Reason_Tier0"]],
    Interv_View_Lbl         = ifelse(tmp_tb[["In_Interv_1perInt_lgl"]],   "Yes", "No"),
    Primary_View_Lbl        = ifelse(tmp_tb[["In_Primary_1perComp_lgl"]], "Yes", "No"),
    Priority_View_Lbl       = ifelse(tmp_tb[["In_Priority_Set_lgl"]],     "Yes", "No"),
    Record_Tier_Key         = trimws(paste(
      ifelse(tmp_tb[["In_Interv_1perInt_lgl"]],   "T0_INTERVENTION", ""),
      ifelse(tmp_tb[["In_Primary_1perComp_lgl"]], "T1_PRIMARY",      ""),
      ifelse(tmp_tb[["In_Priority_Set_lgl"]],     "T2_PRIORITY",     ""),
      "T3_ALL"
    ))
  )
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
