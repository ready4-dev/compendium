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