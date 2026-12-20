
#' Map `report_ls` verdicts to the 4 manuscript table buckets
map_report_verdict_chr <- function(x, roi_gt1_bucket_1L_chr = "Uncertain") {
  v <- trimws(dplyr::coalesce(as.character(x), ""))
  dplyr::case_when(
    v == "CE"                       ~ "Cost-effective",
    v == "Marginally CE"            ~ "Marginal cost-effective",
    v == "Not CE"                   ~ "Not cost-effective",
    v == "ROI > 1 (Judgement call)" ~ roi_gt1_bucket_1L_chr,
    TRUE                            ~ "Uncertain"
  )
}


#' Build a manuscript-style Interventions x Delivery Settings CE summary table
#' @param report_ls `val_html_res_ls[[cohort]][["report_ls"]]`.
#' @param cohort_ls Optional cohort list containing `pipe_ls[["visual_compare_tb"]]`
#'   to pull `Setting_Category`, `Intervention_Category`, `Type_of_EE`, etc.
#' @param tier_1L_chr Analysis tier: `"comp"` (1/Comp), `"interv"` (1/Interv),
#'   `"priority"` (In Priority Set), or `"all"`.
#' @param verdict_col_1L_chr `"Reviewer Verdict"` or `"Auto Verdict"`.
#' @param roi_gt1_bucket_1L_chr Bucket for `"ROI > 1 (Judgement call)"` when using Auto Verdict.
#' @param interv_map_fn Optional function taking the joined tier tibble and returning
#'   a character vector of clean intervention category labels.
#' @param setting_map_fn Optional function taking the joined tier tibble and returning
#'   a character vector of clean delivery setting labels.
#' @param interv_order_chr Optional character vector fixing intervention display order.
#' @param setting_order_chr Order for delivery settings beneath `"All settings"`.
#' @param blank_zero_1L_lgl Logical; render zero counts as `""` in `display_tb`.
#' @param repeat_interv_1L_lgl Logical; repeat intervention name on sub-rows in `display_tb`.
#' @param include_grand_total_1L_lgl Logical; append an `"All interventions"` summary block.
#' @return Named list with `numeric_tb`, `display_tb`, `audit_tb`, and `verdict_counts`.
#' @export
make_manuscript_summary_tb <- function(report_ls,
                                       cohort_ls                  = NULL,
                                       tier_1L_chr                = c("comp", "interv", "priority", "all"),
                                       verdict_col_1L_chr         = c("Reviewer Verdict", "Auto Verdict"),
                                       roi_gt1_bucket_1L_chr      = "Uncertain",
                                       interv_map_fn              = NULL,
                                       setting_map_fn             = NULL,
                                       interv_order_chr           = NULL,
                                       setting_order_chr          = c("Clinical", "Community", "Online", "Telehealth", "Mixed"),
                                       blank_zero_1L_lgl          = TRUE,
                                       repeat_interv_1L_lgl       = FALSE,
                                       include_grand_total_1L_lgl = FALSE) {
  tier_1L_chr        <- match.arg(tier_1L_chr)
  verdict_col_1L_chr <- match.arg(verdict_col_1L_chr)
  bucket_lvls        <- c("Cost-effective", "Marginal cost-effective", "Not cost-effective", "Uncertain")

  ft <- report_ls[["full_tb"]]
  if (!is.data.frame(ft) || nrow(ft) == 0L) stop("report_ls[['full_tb']] is missing or empty.")

  # Attach raw metadata columns from visual_compare_tb using Study ID + .src_row_ord
  vc_tb <- if (is.list(cohort_ls) && "pipe_ls" %in% names(cohort_ls)) {
    cohort_ls[["pipe_ls"]][["visual_compare_tb"]]
  } else {
    NULL
  }
  joined_tb <- ft
  if (is.data.frame(vc_tb) && nrow(vc_tb) > 0L && all(c("Paper_id", ".src_row_ord") %in% names(vc_tb))) {
    extra_cols <- setdiff(
      intersect(c("Intervention_Category", "Intervention_Subcategory", "Setting_Category",
                  "Type_of_EE", "Evaluation_Method", "CE Classification"), names(vc_tb)),
      names(ft)
    )
    if (length(extra_cols) > 0L) {
      vc_key <- vc_tb |>
        dplyr::transmute(
          `Study ID`   = as.character(.data[["Paper_id"]]),
          .src_row_ord = as.character(.data[[".src_row_ord"]]),
          dplyr::across(dplyr::all_of(extra_cols))
        ) |>
        dplyr::distinct(.data[["Study ID"]], .data[[".src_row_ord"]], .keep_all = TRUE)

      joined_tb <- ft |>
        dplyr::mutate(
          `Study ID`   = as.character(.data[["Study ID"]]),
          .src_row_ord = extract_src_ord_chr(.data[["Sheet Row"]])
        ) |>
        dplyr::left_join(vc_key, by = c("Study ID", ".src_row_ord"))

      n_miss <- sum(is.na(joined_tb[[".src_row_ord"]]))
      if (n_miss > 0L) {
        warning(sprintf("%d row(s) in full_tb had no '#N' token in Sheet Row for joining visual_compare_tb.", n_miss))
      }
    }
  }

  # Filter to requested evaluation tier
  work_tb <- switch(
    tier_1L_chr,
    comp     = dplyr::filter(joined_tb, .data[["Primary (1/Comp)"]] == "Yes"),
    interv   = dplyr::filter(joined_tb, .data[["Primary (1/Interv)"]] == "Yes"),
    priority = dplyr::filter(joined_tb, .data[["In Priority Set"]] == "Yes"),
    all      = joined_tb
  )

  # Apply intervention & setting mappers (default cleanly to raw columns with no silent guessing)
  interv_chr <- if (is.function(interv_map_fn)) {
    as.character(interv_map_fn(work_tb))
  } else if ("Intervention_Category" %in% names(work_tb) && any(!is.na(work_tb[["Intervention_Category"]]))) {
    as.character(work_tb[["Intervention_Category"]])
  } else {
    as.character(work_tb[["Intervention"]])
  }
  interv_chr <- trimws(dplyr::coalesce(interv_chr, "Not stated"))
  interv_chr[!nzchar(interv_chr)] <- "Not stated"

  sett_chr <- if (is.function(setting_map_fn)) {
    as.character(setting_map_fn(work_tb))
  } else if ("Setting_Category" %in% names(work_tb)) {
    as.character(work_tb[["Setting_Category"]])
  } else {
    rep("Not stated", nrow(work_tb))
  }
  sett_chr <- trimws(dplyr::coalesce(sett_chr, "Not stated"))
  sett_chr[!nzchar(sett_chr)] <- "Not stated"

  raw_verdict <- as.character(work_tb[[verdict_col_1L_chr]])
  ms_verdict  <- map_report_verdict_chr(raw_verdict, roi_gt1_bucket_1L_chr = roi_gt1_bucket_1L_chr)

  audit_tb <- dplyr::tibble(
    Study_ID           = as.character(work_tb[["Study ID"]]),
    Author_Year        = as.character(work_tb[["Author / Year"]]),
    Sheet_Row          = as.character(work_tb[["Sheet Row"]]),
    Intervention_Raw   = as.character(work_tb[["Intervention"]]),
    Setting_Raw        = if ("Setting_Category" %in% names(work_tb)) as.character(work_tb[["Setting_Category"]]) else NA_character_,
    Intervention       = interv_chr,
    Delivery_Setting   = sett_chr,
    Verdict_Source     = verdict_col_1L_chr,
    Raw_Verdict        = raw_verdict,
    Manuscript_Verdict = ms_verdict
  )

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

  all_by_interv <- count_buckets(audit_tb, "Intervention")
  if (!is.null(interv_order_chr) && length(interv_order_chr) > 0L) {
    i_rank <- match(all_by_interv[["Intervention"]], interv_order_chr)
    i_ord  <- order(dplyr::coalesce(i_rank, 999L), -all_by_interv[["Number of evaluations*"]], all_by_interv[["Intervention"]])
  } else {
    i_ord <- order(-all_by_interv[["Number of evaluations*"]], all_by_interv[["Intervention"]])
  }
  ordered_intervs <- all_by_interv[["Intervention"]][i_ord]
  by_interv_sett  <- count_buckets(audit_tb, c("Intervention", "Delivery_Setting"))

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

  if (isTRUE(include_grand_total_1L_lgl) && nrow(audit_tb) > 0L) {
    gt_vals <- table(factor(audit_tb[["Manuscript_Verdict"]], levels = bucket_lvls))
    gt_row  <- dplyr::tibble(
      Is_Subtotal_lgl           = TRUE,
      Intervention              = "All interventions",
      `Delivery settings`       = "All settings",
      `Number of evaluations*`  = as.integer(sum(gt_vals)),
      `Cost-effective`          = as.integer(gt_vals[["Cost-effective"]]),
      `Marginal cost-effective` = as.integer(gt_vals[["Marginal cost-effective"]]),
      `Not cost-effective`      = as.integer(gt_vals[["Not cost-effective"]]),
      `Uncertain`               = as.integer(gt_vals[["Uncertain"]])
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

  list(
    numeric_tb     = numeric_tb,
    display_tb     = display_tb,
    audit_tb       = audit_tb,
    verdict_counts = table(factor(audit_tb[["Manuscript_Verdict"]], levels = bucket_lvls))
  )
}

#' Parse numbered entries like "(1) Telehealth \r\n(2) Online" into a named vector
get_numbered_entries_chr <- function(x) {
  txt <- gsub("\r\n|\r", "\n", dplyr::coalesce(as.character(x), ""))
  txt <- trimws(txt)
  if (!nzchar(txt)) return(character(0))

  pos <- gregexpr("\\(\\s*[0-9]+\\s*\\)", txt)[[1L]]
  if (length(pos) == 1L && pos[1L] == -1L) return(character(0))

  lens <- attr(pos, "match.length")
  # Bail out cleanly if syntax contains ranges like "(1)-(4)" or "(1)-(2)"
  if (grepl("\\)\\s*[-–]\\s*\\(", txt)) return(character(0))

  vals <- character(length(pos))
  keys <- character(length(pos))
  for (i in seq_along(pos)) {
    k_raw   <- substr(txt, pos[i], pos[i] + lens[i] - 1L)
    keys[i] <- gsub("[^0-9]", "", k_raw)
    start_j <- pos[i] + lens[i]
    end_j   <- if (i < length(pos)) pos[i + 1L] - 1L else nchar(txt)
    vals[i] <- trimws(substr(txt, start_j, end_j))
  }
  keep <- nzchar(vals)
  stats::setNames(vals[keep], keys[keep])
}

#' Extract row index N from Sheet Row labels like "Row 36 (#95)"
extract_summary_row_idx_int <- function(x) {
  txt <- dplyr::coalesce(as.character(x), "")
  m   <- regexpr("Row\\s+[0-9]+", txt)
  out <- rep(NA_integer_, length(txt))
  ok  <- m > 0L
  out[ok] <- suppressWarnings(as.integer(gsub("[^0-9]", "", regmatches(txt, m))))
  out
}

#' Normalise setting labels from summary tables
transform_setting_lbl_chr <- function(x, non_clinical_lbl_1L = "Community") {
  out <- trimws(sub("[:;,.\\s]+\\z", "", gsub("\r\n|\r|\n", " ", dplyr::coalesce(as.character(x), "")), perl = TRUE))
  low <- tolower(out)
  dplyr::case_when(
    !nzchar(low)                                       ~ "Not stated",
    grepl("^clinical\\b", low)                         ~ "Clinical",
    grepl("^non[- ]?clinical\\b|^community\\b", low)   ~ non_clinical_lbl_1L,
    grepl("^online\\b", low)                           ~ "Online",
    grepl("^telehealth\\b", low)                       ~ "Telehealth",
    grepl("^mixed\\b", low)                            ~ "Mixed",
    TRUE                                               ~ out
  )
}

#' Normalise intervention category labels (case-insensitive tidy + optional rename map)
transform_interv_lbl_chr <- function(x, rename_chr = NULL) {
  out <- trimws(gsub("\\s+", " ", dplyr::coalesce(as.character(x), "")))
  out[!nzchar(out)] <- "Not stated"
  low <- tolower(out)
  # Collapse known case variants while preserving preferred sentence case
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

#' Map a raw CE text token to one of the 4 manuscript verdict buckets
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


#' Row-by-row reconciliation between updated_inputs_ls[["summary"]] and report_ls[["full_tb"]]
#' @export
make_manuscript_reconciliation_ls <- function(ms_mirror_ls,
                                              report_ls,
                                              tier_1L_chr        = c("comp", "interv", "priority", "all"),
                                              verdict_col_1L_chr = c("Reviewer Verdict", "Auto Verdict")) {
  tier_1L_chr        <- match.arg(tier_1L_chr)
  verdict_col_1L_chr <- match.arg(verdict_col_1L_chr)
  bucket_lvls        <- c("Cost-effective", "Marginal cost-effective", "Not cost-effective", "Uncertain")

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
      summary_row_idx = extract_summary_row_idx_int(.data[["Sheet Row"]]),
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
      MS_n    = dplyr::n(),
      MS_CE   = sum(.data[["Manuscript_Verdict"]] == "Cost-effective"),
      MS_Marg = sum(.data[["Manuscript_Verdict"]] == "Marginal cost-effective"),
      MS_Not  = sum(.data[["Manuscript_Verdict"]] == "Not cost-effective"),
      MS_Unc  = sum(.data[["Manuscript_Verdict"]] == "Uncertain"),
      .groups = "drop"
    )

  row_cmp_tb <- dplyr::full_join(ms_rows, rep_rows, by = c("summary_row_idx", "Study_ID")) |>
    dplyr::mutate(
      dplyr::across(c("MS_n", "MS_CE", "MS_Marg", "MS_Not", "MS_Unc",
                      "Tier_n", "Tier_CE", "Tier_Marg", "Tier_Not", "Tier_Unc"),
                    ~ dplyr::coalesce(as.integer(.x), 0L)),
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
