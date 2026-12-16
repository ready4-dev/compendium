#' Read Raw EAG Workbooks, Classifications, Effectiveness Reviews, and Overrides
#'
#' Ingests Australian and international classification sheets, international
#' summary and extended workbooks, clinical effectiveness review sheets,
#' stakeholder nominations, and optional QA override CSVs, returning an ingest
#' audit summary alongside the parsed tables.
#'
#' @param paths_ls Named character list of input file and directory paths
#'   (`ce_workbook_1L`, `intl_summary_1L`, `intl_ext_dir_1L`,
#'   `effectiveness_1L`, `nominations_1L`, and optional `qa_overrides_37_1L`).
#' @param verbose_1L_lgl Logical scalar; if `TRUE`, prints a one-line ingest
#'   audit summary to the console.
#' @param aus_sheet_1L Sheet name for Australian classifications in `ce_workbook_1L`.
#' @param intl_sheet_1L Sheet name for international classifications in `ce_workbook_1L`.
#' @param intl_sum_sheet_1L Sheet name for international summary records in `intl_summary_1L`.
#' @param eff_cochrane_sheet_1L Sheet name for Cochrane/Orygen effectiveness evidence.
#' @param eff_aps_sheet_1L Sheet name for APS review effectiveness evidence.
#'
#' @return A named list containing `paths_ls`, ingested tibbles, and `ingest_audit_ls`.
#' @export
read_eag_inputs_ls <- function(
    paths_ls,
    verbose_1L_lgl        = TRUE,
    aus_sheet_1L          = "Australian",
    intl_sheet_1L         = "International",
    intl_sum_sheet_1L     = "ALL (BI)",
    eff_cochrane_sheet_1L = "Cochrane + Orygen Evidence",
    eff_aps_sheet_1L      = "APS Review (2024)"
) {
  aus_classifications_tb <- readxl::read_xlsx(paths_ls[["ce_workbook_1L"]], sheet = aus_sheet_1L)
  int_classifications_tb <- readxl::read_xlsx(paths_ls[["ce_workbook_1L"]], sheet = intl_sheet_1L)
  intl_summary_tb        <- readxl::read_xlsx(paths_ls[["intl_summary_1L"]], sheet = intl_sum_sheet_1L)

  ext_files_chr <- list.files(
    path       = paths_ls[["intl_ext_dir_1L"]],
    pattern    = "^[^~].*\\.xlsx$",
    full.names = TRUE
  )
  intl_extended_tb <- purrr::map_dfr(ext_files_chr, function(f_1L) {
    data_tb <- readxl::read_xlsx(f_1L)
    if (!"Results" %in% names(data_tb)) {
      data_tb <- dplyr::rename(
        data_tb,
        Results = "Cost-effectiveness outcomes (original currency; not yet converted to 2024 AUD)"
      )
    }
    data_tb %>%
      dplyr::select(c("paper_id", "Results")) %>%
      dplyr::mutate(paper_id = stringr::str_squish(as.character(.data[["paper_id"]])))
  })

  eff_1_tb <- readxl::read_xlsx(paths_ls[["effectiveness_1L"]], sheet = eff_cochrane_sheet_1L) %>%
    dplyr::select(-dplyr::any_of(c(
      "Lead author, Year", "paper_id", "Number of studies (+ types)",
      "Any from Australia?", "Key findings", "Quality", "Setting or context"
    )))
  eff_2_tb <- readxl::read_xlsx(paths_ls[["effectiveness_1L"]], sheet = eff_aps_sheet_1L) %>%
    dplyr::rename("PF category" = "PF Category:\r\nStructured Psychological Therapies (SPT)") %>%
    dplyr::select(-dplyr::any_of(c("Level of evidence", "Notes")))
  effectiveness_tb <- dplyr::bind_rows(eff_1_tb, eff_2_tb)

  nominations_tb <- readxl::read_xlsx(paths_ls[["nominations_1L"]]) %>%
    dplyr::filter(.data[["Candidate code"]] != "NO") %>%
    dplyr::select(-dplyr::any_of(c(
      "In CE file?", "Is it CE?", "In Effectiveness file?",
      "Other Effectiveness Evidence? (eg grey lit)", "My thoughts", "Notes"
    )))

  qa_overrides_37_tb <- if (!is.null(paths_ls[["qa_overrides_37_1L"]]) &&
                            file.exists(paths_ls[["qa_overrides_37_1L"]])) {
    readr::read_csv(paths_ls[["qa_overrides_37_1L"]], show_col_types = FALSE)
  } else {
    NULL
  }

  sum_ids_chr <- unique(stringr::str_squish(as.character(intl_summary_tb[["paper_id"]])))
  cls_ids_chr <- unique(stringr::str_squish(as.character(int_classifications_tb[["paper_id"]])))
  dup_ext_ids <- unique(intl_extended_tb[["paper_id"]][duplicated(intl_extended_tb[["paper_id"]])])

  ingest_audit_ls <- list(
    missing_from_extended_ids   = setdiff(sum_ids_chr, unique(intl_extended_tb[["paper_id"]])),
    duplicate_extended_ids      = dup_ext_ids,
    missing_from_intl_class_ids = setdiff(sum_ids_chr, cls_ids_chr)
  )

  if (isTRUE(verbose_1L_lgl)) {
    cat(
      "Ingested inputs | Intl summary papers:", length(sum_ids_chr),
      "| Missing from extended:", length(ingest_audit_ls[["missing_from_extended_ids"]]),
      "| Duplicate extended IDs:", length(dup_ext_ids),
      "| Unmatched in Intl PF classifications:", length(ingest_audit_ls[["missing_from_intl_class_ids"]]), "\n"
    )
  }

  list(
    paths_ls               = paths_ls,
    aus_classifications_tb = aus_classifications_tb,
    int_classifications_tb = int_classifications_tb,
    intl_summary_tb        = intl_summary_tb,
    intl_extended_tb       = intl_extended_tb,
    effectiveness_tb       = effectiveness_tb,
    nominations_tb         = nominations_tb,
    qa_overrides_37_tb     = qa_overrides_37_tb,
    ingest_audit_ls        = ingest_audit_ls
  )
}