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

#' Read Full-Detail Effectiveness Evidence Mapped to PF Hierarchy
#'
#' Reads both effectiveness review sheets without dropping study-level columns,
#' harmonizes Planning Framework (PF) categories via
#' `transform_to_harmonize_pf_taxonomy()`, explodes multi-PF rows while tracking
#' unique source rows (`.eff_row_id`), and attaches the 5-chapter PF hierarchy.
#'
#' @param eff_xlsx_1L Path to the effectiveness Excel workbook
#'   (e.g., `ingested_ls[["paths_ls"]][["effectiveness_1L"]]`).
#' @param eff_cochrane_sheet_1L Sheet name for Cochrane/Orygen evidence.
#' @param eff_aps_sheet_1L Sheet name for APS Review evidence.
#' @param drop_excluded_1L_lgl Logical; passed to `add_pf_parent_hierarchy_tb()`.
#' @return A list with `eff_long_tb`, `eff_raw_n_1L_int`, and `parent_summary_tb`.
#' @export
read_effectiveness_detail_ls <- function(
    eff_xlsx_1L,
    eff_cochrane_sheet_1L = "Cochrane + Orygen Evidence",
    eff_aps_sheet_1L      = "APS Review (2024)",
    drop_excluded_1L_lgl  = TRUE
) {
  stopifnot(file.exists(eff_xlsx_1L))

  norm_hdr_chr <- function(x) {
    stringr::str_to_lower(stringr::str_squish(gsub("[\r\n]+", " ", x)))
  }

  pick_col_chr <- function(df, candidates_chr) {
    nm_norm <- norm_hdr_chr(names(df))
    for (cand in candidates_chr) {
      idx <- which(nm_norm == norm_hdr_chr(cand))
      if (length(idx) > 0L) {
        return(stringr::str_squish(dplyr::coalesce(as.character(df[[idx[1L]]]), "")))
      }
    }
    rep("", nrow(df))
  }

  standardize_sheet_tb <- function(sheet_1L) {
    raw_tb <- readxl::read_xlsx(eff_xlsx_1L, sheet = sheet_1L, col_types = "text")
    raw_tb <- dplyr::filter(raw_tb, dplyr::if_any(dplyr::everything(), ~ !is.na(.x) & nzchar(trimws(.x))))

    tibble::tibble(
      Source_Sheet        = sheet_1L,
      Paper_ID            = pick_col_chr(raw_tb, c("paper_id", "Study ID")),
      PF_Category_Raw     = pick_col_chr(raw_tb, c(
        "PF category",
        "PF Category: Structured Psychological Therapies (SPT)",
        "PF Category"
      )),
      Lead_Author_Year    = pick_col_chr(raw_tb, c(
        "Lead author, Year", "Lead author / Year", "Author, Year", "Author / Year", "Citation"
      )),
      Source_Of_Evidence  = pick_col_chr(raw_tb, c("Source of evidence")),
      Intervention_Desc   = pick_col_chr(raw_tb, c("Intervention description")),
      SPT_Code            = pick_col_chr(raw_tb, c("SPT code")),
      Number_Of_Studies   = pick_col_chr(raw_tb, c("Number of studies (+ types)", "Number of studies")),
      Australian_Studies  = pick_col_chr(raw_tb, c("Any from Australia?", "Australian studies")),
      Setting_Context     = pick_col_chr(raw_tb, c("Setting or context", "Setting / Context", "Setting")),
      Format_A            = pick_col_chr(raw_tb, c("Format A - delivery modality", "Format A \u2013 delivery modality")),
      Format_B            = pick_col_chr(raw_tb, c("Format B - delivery arrangement", "Format B \u2013 delivery arrangement")),
      Pop_Age_Code        = pick_col_chr(raw_tb, c("Population age code")),
      Pop_Other_Code      = pick_col_chr(raw_tb, c("Population other code")),
      Severity_Code       = pick_col_chr(raw_tb, c("Severity code")),
      Disorder_Code       = pick_col_chr(raw_tb, c("Disorder code")),
      Deliverer           = pick_col_chr(raw_tb, c("Intervention deliverer")),
      Key_Findings        = pick_col_chr(raw_tb, c("Key findings")),
      Effective_Raw       = pick_col_chr(raw_tb, c("Effective", "Effective?")),
      Quality_Of_Evidence = pick_col_chr(raw_tb, c("Quality", "Quality of evidence", "Level of evidence"))
    )
  }

  eff_all_tb <- dplyr::bind_rows(
    standardize_sheet_tb(eff_cochrane_sheet_1L),
    standardize_sheet_tb(eff_aps_sheet_1L)
  ) %>%
    dplyr::mutate(
      .eff_row_id        = dplyr::row_number(),
      Source_Of_Evidence = dplyr::if_else(nzchar(.data[["Source_Of_Evidence"]]), .data[["Source_Of_Evidence"]], .data[["Source_Sheet"]]),
      Format_B           = stringr::str_replace_all(.data[["Format_B"]], c(
        "Indiviudal"          = "Individual",
        ", Group\\b"          = ", group",
        ", combo\\b"          = ", combined"
      )),
      Effective = dplyr::case_when(
        stringr::str_to_lower(.data[["Effective_Raw"]]) == "yes"       ~ "Yes",
        stringr::str_to_lower(.data[["Effective_Raw"]]) == "no"        ~ "No",
        stringr::str_to_lower(.data[["Effective_Raw"]]) == "uncertain" ~ "Uncertain",
        TRUE                                                           ~ .data[["Effective_Raw"]]
      ),
      Class_PF_Category = dplyr::if_else(
        stringr::str_to_lower(.data[["PF_Category_Raw"]]) == "care coordination and liaison consultation",
        "Care Coordination and Liaison Services | Consultation Liaison",
        .data[["PF_Category_Raw"]]
      ),
      Class_SPT_Code    = .data[["SPT_Code"]]
    ) %>%
    transform_to_harmonize_pf_taxonomy() %>%
    dplyr::mutate(
      PF_Category = dplyr::coalesce(dplyr::na_if(.data[["Class_PF_Category"]], ""), "Other"),
      SPT_Code    = dplyr::coalesce(.data[["Class_SPT_Code"]], "")
    ) %>%
    dplyr::select(-dplyr::any_of(c("Class_PF_Category", "Class_SPT_Code", "Effective_Raw")))

  eff_long_tb <- eff_all_tb %>%
    tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
    dplyr::mutate(PF_Category = dplyr::coalesce(dplyr::na_if(stringr::str_squish(.data[["PF_Category"]]), ""), "Other")) %>%
    add_pf_parent_hierarchy_tb(drop_excluded_1L_lgl = drop_excluded_1L_lgl)

  parent_summary_tb <- eff_long_tb %>%
    dplyr::group_by(.data[["PF_Parent_Category"]]) %>%
    dplyr::summarise(
      Unique_Rows_N = dplyr::n_distinct(.data[[".eff_row_id"]]),
      Sum_Sub_N     = dplyr::n(),
      Unique_Yes_N  = dplyr::n_distinct(.data[[".eff_row_id"]][.data[["Effective"]] == "Yes"]),
      Unique_No_N   = dplyr::n_distinct(.data[[".eff_row_id"]][.data[["Effective"]] == "No"]),
      Unique_Unc_N  = dplyr::n_distinct(.data[[".eff_row_id"]][grepl("uncertain", .data[["Effective"]], ignore.case = TRUE)]),
      .groups       = "drop"
    )

  list(
    eff_long_tb       = eff_long_tb,
    eff_raw_n_1L_int  = nrow(eff_all_tb),
    parent_summary_tb = parent_summary_tb
  )
}

#' Read All 7 Classification Domains Cleanly from Note_and_Codes_FINAL.xlsx
#'
#' Dynamically locates each section header inside the "Notes & Codes" sheet so
#' cross-section tokens (`MIXED`, `NS`, `UNCLEAR`) never collide and Population
#' other codes stop cleanly before the Disorder section.
#'
#' @param nc_xlsx_1L Path to `Note_and_Codes_FINAL.xlsx`.
#' @return Tibble with columns `Code_Group`, `Code`, and `Label`.
#' @export
read_vc_codebook_tb <- function(nc_xlsx_1L) {
  stopifnot(file.exists(nc_xlsx_1L))

  nc_raw_tb <- readxl::read_xlsx(
    nc_xlsx_1L,
    sheet        = "Notes & Codes",
    col_names    = FALSE,
    col_types    = "text",
    .name_repair = "minimal"
  )
  norm_cell <- function(x) {
    stringr::str_squish(gsub("[\r\n]+", " ", dplyr::coalesce(as.character(x), "")))
  }
  c1_chr <- norm_cell(nc_raw_tb[[1L]])
  c2_chr <- norm_cell(nc_raw_tb[[2L]])
  hdr_i  <- which(nzchar(c1_chr) & !nzchar(c2_chr))

  find_row <- function(pat_1L, fallback_i) {
    hit <- hdr_i[grepl(pat_1L, c1_chr[hdr_i], ignore.case = TRUE)]
    if (length(hit) > 0L) hit[1L] else fallback_i
  }

  r_spt <- find_row("^SPT codes",                  39L)
  r_fa  <- find_row("^Format A codes",            114L)
  r_fb  <- find_row("^Format B codes",            127L)
  r_pa  <- find_row("^Population age codes",      137L)
  r_po  <- find_row("^Population other codes",    144L)
  r_dis <- find_row("^Disorder code",             169L)
  r_sev <- find_row("^Severity code",             217L)
  r_end <- find_row("^Effectiveness Codes",       246L)

  sections_ls <- list(
    "Disorder codes"                          = c(r_dis + 1L, r_sev - 1L),
    "Severity codes"                          = c(r_sev + 1L, r_end - 1L),
    "Population age codes"                    = c(r_pa  + 1L, r_po  - 1L),
    "Population other codes"                  = c(r_po  + 1L, r_dis - 1L),
    "SPT codes"                               = c(r_spt + 1L, r_fa  - 1L),
    "Format A \u2013 Delivery Modality codes" = c(r_fa  + 1L, r_fb  - 1L),
    "Format B \u2013 Delivery Arrangement codes" = c(r_fb + 1L, r_pa - 1L)
  )

  out_ls <- lapply(names(sections_ls), function(grp_1L) {
    rng  <- sections_ls[[grp_1L]]
    idx  <- seq.int(max(1L, rng[1L]), min(length(c1_chr), rng[2L]))
    c1   <- c1_chr[idx]
    c2   <- c2_chr[idx]
    keep <- nzchar(c1) & nzchar(c2) & !grepl("^note\\s*:", c1, ignore.case = TRUE)
    tibble::tibble(Code_Group = grp_1L, Code = c1[keep], Label = c2[keep])
  })

  dplyr::bind_rows(out_ls)
}
