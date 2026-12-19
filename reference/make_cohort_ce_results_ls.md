# Build Cohort Cost-Effectiveness Results Bundle

Runs cleaning, classification, summary aggregation, and optional HTML
export for a single study cohort.

## Usage

``` r
make_cohort_ce_results_ls(
  cohort_1L_chr,
  ingested_ls,
  export_html_1L_lgl = (cohort_1L_chr == "Australia"),
  grain_cols_chr = NULL,
  perspective_priority_chr = c("Healthcare", "Payer", "Societal"),
  exclude_interventions_chr = character(0),
  exclude_neuromod_1L_lgl = FALSE,
  exclude_med_proc_1L_lgl = FALSE,
  exclude_qa_pattern_1L_chr = NULL,
  exclude_conv_statuses_chr = NULL,
  include_reviewer_ce_1L_lgl = TRUE,
  reviewer_ce_cols_chr = c("CE_Code_Raw", "CE_Effective_Raw"),
  allow_ce_only_lgl = TRUE,
  ee_exclusive_chr = NULL,
  ee_priority_chr = c("CUA", "CBA", "CEA"),
  treat_nb_as_cba_1L_lgl = TRUE,
  inherit_dom_cua_1L_chr = "paper",
  dedup_within_cba_1L_lgl = FALSE,
  aus_summary_file_1L_chr = "Consolidated DE_QA_AUS_30102026.xlsx",
  aus_summary_sheet_1L_chr = "Sum Tab Interv Reclass",
  aus_extended_file_1L_chr = "DE_extended_TEMP_realigned.rds",
  aus_extended_sheet_1L_chr = NA_character_
)
```

## Arguments

- cohort_1L_chr:

  Scalar character string naming the target cohort (e.g., `"Australia"`
  or `"International"`).

- ingested_ls:

  Named list of ingested EAG workbook sheets and metadata.

- export_html_1L_lgl:

  Logical scalar; whether to write standalone HTML tables for the cohort
  bundle.

- grain_cols_chr:

  Character vector specifying the columns that define the grain the
  represent a unique strata.

- perspective_priority_chr:

  Perspective priority sequence.

- exclude_interventions_chr:

  Character vector of intervention labels or prefixes to exclude, or
  `NULL` / `character(0)` to exclude none. Defaults to `character(0)`
  (no interventions excluded by default).

- exclude_neuromod_1L_lgl:

  Logical scalar; if `TRUE`, excludes neuromodulation arms (matching
  regex terms across `Final_Intervention` and `Class_SPT_Code`, plus
  International `Intervention_Description_Code == "Neuromodulation"`).
  Defaults to `FALSE`.

- exclude_med_proc_1L_lgl:

  Logical scalar; if `TRUE`, excludes sole
  `"Medications and procedures (out of scope)"` rows, strips that label
  from multi-category `Class_PF_Category` strings, and excludes
  pharmacotherapy arms (`pharmacotherapy`, `sertraline`, `esketamine`,
  `ketamine`). Defaults to `FALSE`.

- exclude_qa_pattern_1L_chr:

  Pattern defining QA flags that trigger record exclusions.

- exclude_conv_statuses_chr:

  Character vector of `conversion_audit_tb` `Audit_Status` values
  triggering record exclusions, or `NULL` (default) to use the pipeline
  default (`c("Implausible_Conversion", "Minor_Source_Diff")`). Pass
  `character(0)` to disable conversion-audit exclusions.

- include_reviewer_ce_1L_lgl:

  Logical, use reviewer assessments of cost-effectiveness where
  available,

- reviewer_ce_cols_chr:

  Character vector specifying the columns that define reviewer
  assessments of cost-effectiveness.

- allow_ce_only_lgl:

  Logical scalar; if `TRUE` (default), retains rows with any
  cost-effectiveness value, status, or reviewer code even when
  incremental cost/outcome fields are missing. If `FALSE`, restricts to
  rows with a complete cost-outcome-CE trio or `Dominant`/`Dominated`
  status.

- ee_exclusive_chr:

  Character vector of row-level economic evaluation (EE) types where at
  most one type may remain per comparison (e.g., `c("CUA", "CBA")`), or
  `NULL` (default) to skip EE-type deduplication. Evaluated via
  [`make_ee_type_filter_ls()`](https://ready4-dev.github.io/compendium/reference/make_ee_type_filter_ls.md).

- ee_priority_chr:

  Character vector ranking preferred EE types when multiple entries from
  `ee_exclusive_chr` appear in the same comparison (default
  `c("CUA", "CBA", "CEA")`).

- treat_nb_as_cba_1L_lgl:

  Logical scalar; if `TRUE` (default), maps net-benefit rows
  (`INMB`/`NMB`, detailed type `"NB"`) to `"CBA"` when evaluating
  `ee_exclusive_chr`.

- inherit_dom_cua_1L_chr:

  Character scalar specifying the scope (`"paper"`, `"summary_row"`, or
  `"none"`; default `"paper"`) over which unlabelled
  `Dominant`/`Dominated` ICER rows (`"ICER_Unk"`) inherit `"CUA"` when a
  `CUA` row is present.

- dedup_within_cba_1L_lgl:

  Logical scalar; if `TRUE`, retains only the highest-priority statistic
  type among surviving `CBA`/`NB` rows per comparison using
  [`add_ee_type_cols()`](https://ready4-dev.github.io/compendium/reference/add_ee_type_cols.md)'s
  default `cba_stat_priority_chr` (`c("INMB", "NMB", "BCR", "ROI")`).
  Default is `FALSE`.

- aus_summary_file_1L_chr:

  Name of file with Australian summary input data.

- aus_summary_sheet_1L_chr:

  Name of sheet (if any) of excel workbook containing Australian summary
  input data.

- aus_extended_file_1L_chr:

  Name of file with Australian extended input data.

- aus_extended_sheet_1L_chr:

  Name of sheet (if any) of excel workbook containing Australian
  extended input data.

## Value

Named list containing `cfg_ls`, `pipe_ls`, `clean_tb`, `classified_tb`,
`summary_tb`, `html_path_1L`, `qa_audit_ls` (International only;
otherwise `NULL`), and `ee_dropped_tb` (tibble of rows removed by
[`make_ee_type_filter_ls()`](https://ready4-dev.github.io/compendium/reference/make_ee_type_filter_ls.md),
or `NULL` when `ee_exclusive_chr` is `NULL`).
