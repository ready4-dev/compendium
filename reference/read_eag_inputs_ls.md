# Read Raw EAG Workbooks, Classifications, Effectiveness Reviews, and Overrides

Ingests Australian and international classification sheets,
international summary and extended workbooks, clinical effectiveness
review sheets, stakeholder nominations, and optional QA override CSVs,
returning an ingest audit summary alongside the parsed tables.

## Usage

``` r
read_eag_inputs_ls(
  paths_ls,
  verbose_1L_lgl = TRUE,
  aus_sheet_1L = "Australian",
  intl_sheet_1L = "International",
  intl_sum_sheet_1L = "ALL (BI)",
  eff_cochrane_sheet_1L = "Cochrane + Orygen Evidence",
  eff_aps_sheet_1L = "APS Review (2024)"
)
```

## Arguments

- paths_ls:

  Named character list of input file and directory paths
  (`ce_workbook_1L`, `intl_summary_1L`, `intl_ext_dir_1L`,
  `effectiveness_1L`, `nominations_1L`, and optional
  `qa_overrides_37_1L`).

- verbose_1L_lgl:

  Logical scalar; if `TRUE`, prints a one-line ingest audit summary to
  the console.

- aus_sheet_1L:

  Sheet name for Australian classifications in `ce_workbook_1L`.

- intl_sheet_1L:

  Sheet name for international classifications in `ce_workbook_1L`.

- intl_sum_sheet_1L:

  Sheet name for international summary records in `intl_summary_1L`.

- eff_cochrane_sheet_1L:

  Sheet name for Cochrane/Orygen effectiveness evidence.

- eff_aps_sheet_1L:

  Sheet name for APS review effectiveness evidence.

## Value

A named list containing `paths_ls`, ingested tibbles, and
`ingest_audit_ls`.
