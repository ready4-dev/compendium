#' Print an EE-type deduplication audit summary to console
#' @param ee_filter_ls Named list returned by `make_ee_type_filter_ls()`.
#' @param label_1L_chr Cohort label for console output.
#' @return Invisibly returns `NULL`.
#' @export
print_ee_type_audit <- function(ee_filter_ls, label_1L_chr) {
  tagged_tb  <- ee_filter_ls[["tagged_tb"]]
  kept_tb    <- ee_filter_ls[["kept_tb"]]
  dropped_tb <- ee_filter_ls[["dropped_tb"]]

  agr_fn <- function(df) {
    ok <- sum(df[["CE_Algo_Matches_Reviewer_lgl"]] %in% TRUE)
    nn <- sum(!is.na(df[["CE_Algo_Matches_Reviewer_lgl"]]))
    sprintf("%d/%d (%.1f%%)", ok, nn, 100 * ok / nn)
  }
  agr_txt <- if ("CE_Algo_Matches_Reviewer_lgl" %in% names(tagged_tb)) {
    paste0(" | agree: ", agr_fn(tagged_tb), " -> ", agr_fn(kept_tb))
  } else {
    ""
  }

  cat(sprintf("\n=== %s: %d -> %d rows (%d dropped, %d papers)%s ===\n",
              label_1L_chr, nrow(tagged_tb), nrow(kept_tb), nrow(dropped_tb),
              dplyr::n_distinct(dropped_tb[["Paper_id"]]), agr_txt))
  cat("Inherited CUA rows:", sum(tagged_tb[[".inherited_cua"]]), "\n")

  if (nrow(dropped_tb) > 0L) {
    cat("-- Dropped rows --\n")
    dropped_tb |>
      dplyr::transmute(
        id  = .data[["Paper_id"]],
        sr  = .data[[".summary_row_id"]],
        per = substr(dplyr::coalesce(.data[["Perspective"]], ""), 1, 10),
        th  = .data[["Time_Horizon"]],
        st  = .data[["Statistic_Type"]],
        ee  = .data[["EE_Type_Detail"]],
        txt = substr(gsub("[\\r\\n]+", " ", dplyr::coalesce(.data[["Final_Result_Text"]], ""), perl = TRUE), 1, 36)
      ) |>
      as.data.frame() |>
      print(right = FALSE, row.names = FALSE)
  }
  invisible(NULL)
}

#' Print Full Diagnostic Audit Trace for a Single Paper
#'
#' Prints raw summary and extended rows, Stage 1 ontology warnings,
#' summary-vs-extended CE source comparisons, Stage 1 master rows, and Stage 2
#' QA audit rows for a single `Paper_id`.
#'
#' @param paper_id_chr Character or numeric scalar identifying the `Paper_id` to inspect.
#' @param pipe_ls Named list returned by the extraction and QA pipeline.
#' @param raw_data_ls Optional fallback list containing `summary` and `extended`
#'   tibbles if not present in `pipe_ls$updated_inputs_ls`.
#'
#' @return Invisibly returns `as.character(paper_id_chr)`.
#' @export
print_paper <- function(paper_id_chr, pipe_ls, raw_data_ls = NULL) {
  pid <- as.character(paper_id_chr)

  print_kv_block <- function(df, cols_chr, heading_chr) {
    cat("\n--- ", heading_chr, " ---\n", sep = "")
    if (is.null(df) || nrow(df) == 0L) {
      cat("(no rows)\n")
      return(invisible(NULL))
    }
    cols_use <- intersect(cols_chr, names(df))
    for (r in seq_len(nrow(df))) {
      if (nrow(df) > 1L) cat(sprintf("[Row %d]\n", r))
      for (col_nm in cols_use) {
        val <- df[[col_nm]][[r]]
        cat(sprintf("  %s: %s\n", col_nm, if (is.na(val)) "<NA>" else as.character(val)))
      }
    }
  }

  sum_tb <- pipe_ls$updated_inputs_ls$summary %||% raw_data_ls$summary
  ext_tb <- pipe_ls$updated_inputs_ls$extended %||% raw_data_ls$extended

  if (!is.null(sum_tb)) {
    sum_ce_cols <- get_summary_ce_result_cols(sum_tb)
    sum_row <- dplyr::filter(sum_tb, as.character(.data$Paper_id) == pid)
    print_kv_block(
      sum_row,
      c(
        "Paper_id", "Lead author (Year)", "Evaluation methods", "Perspective", "Time horizon",
        "Year of pricing & Discounting", "Intervention description", "Comparator",
        "Costs", "Outcomes", sum_ce_cols, "Quality"
      ),
      paste0("RAW SUMMARY (Paper ", pid, ")")
    )
  }

  if (!is.null(ext_tb)) {
    id_col  <- intersect(c("Paper_id", "paper_id"), names(ext_tb))[1L]
    ext_row <- dplyr::filter(ext_tb, as.character(.data[[id_col]]) == pid)
    print_kv_block(
      ext_row,
      c(
        id_col, "Author_Year", "Country", "Year_of_Pricing", "Type_of_EE",
        "No. intervention evaluated", "Comparator", "ICER_Text", "ICER/ROI/BCR", "Results"
      ),
      paste0("RAW EXTENDED (Paper ", pid, ")")
    )
  }

  wq_tb <- pipe_ls$review_gates$gate1_ontology_and_grain$warning_queue_tb
  cat("\n--- GATE 1 WARNING QUEUE ---\n")
  if (!is.null(wq_tb) && "Paper_id" %in% names(wq_tb)) {
    print(dplyr::filter(wq_tb, as.character(.data$Paper_id) == pid), width = Inf, n = Inf)
  } else {
    cat("(none)\n")
  }

  cmp_tb <- pipe_ls$stage1_ls$ce_comparison_tb
  cat("\n--- STAGE 1 CE SOURCE COMPARISON (Summary vs Extended) ---\n")
  if (!is.null(cmp_tb) && "Paper_id" %in% names(cmp_tb)) {
    print(dplyr::filter(cmp_tb, as.character(.data$Paper_id) == pid), width = Inf, n = Inf)
  } else {
    cat("(none)\n")
  }

  m1_tb <- pipe_ls$stage1_ls$master_tb
  cat("\n--- STAGE 1 MASTER TABLE ---\n")
  print(
    dplyr::filter(m1_tb, as.character(.data$Paper_id) == pid) %>%
      dplyr::select(dplyr::any_of(c(
        "Paper_id", "Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon",
        "Outcome_Measure", "Statistic_Type", "Cost_Effectiveness_Status", "Cost_Effectiveness_Value",
        "CI_Lower_Value_Adjusted", "CI_Upper_Value_Adjusted", "Incremental_Cost",
        "Incremental_Outcome", "Evaluation_Assembly_Mode", "Final_Result_Text"
      ))),
    width = Inf, n = Inf
  )

  qa_tb <- pipe_ls$stage2_ls$qa_audit_tb
  if (!is.null(qa_tb) && "Paper_id" %in% names(qa_tb)) {
    cat("\n--- STAGE 2 QA AUDIT ---\n")
    print(dplyr::filter(qa_tb, as.character(.data$Paper_id) == pid), width = Inf, n = Inf)
  }

  invisible(pid)
}

#' Print concise console summary (filename only; full paths redacted for public-repo safety)
#' @param res_ls Either a single list returned by `write_validation_report_html()`
#'   or a named list of multiple such results.
#' @return Invisibly returns `res_ls`.
#' @export
print_validation_summary <- function(res_ls) {
  items_ls <- if (is.list(res_ls) && all(c("path", "report_ls") %in% names(res_ls))) {
    list(res_ls)
  } else {
    res_ls
  }

  for (item in items_ls) {
    rep  <- item[["report_ls"]]
    pth  <- item[["path"]]
    f_mb <- if (file.exists(pth)) round(file.info(pth)[["size"]] / (1024 * 1024), 2L) else NA_real_
    cat(sprintf("\n================ %s (%s MB) ================\n", rep[["cohort_1L"]], f_mb))
    cat(sprintf("File: %s\n", basename(pth)))
    cat(sprintf("Perspective priority: %s\n", rep[["persp_order_lbl_1L"]]))
    cat(sprintf(
      "Records: %d (1/Interv) | %d (1/Comp) | %d (Priority) | %d (All) | %d Studies\n",
      rep[["n_interv"]], rep[["n_primary"]], rep[["n_priority"]], rep[["n_all"]], rep[["n_studies"]]
    ))
    cat(sprintf(
      "Tab 2 Data Input Issues: %d High / %d Total (incl. %d excluded rows in %d studies)\n",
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
