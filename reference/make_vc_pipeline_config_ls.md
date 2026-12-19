# Build Visual-Comparison Pipeline Configuration

Creates a structured configuration list for batch visual-comparison and
reporting runs.

## Usage

``` r
make_vc_pipeline_config_ls(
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
)
```

## Arguments

- batch_id_1L_chr:

  Scalar character string identifying the visual-comparison batch run.

- input_dir_1L_chr:

  Scalar directory path containing raw input workbooks.

- output_dir_1L_chr:

  Scalar directory path where pipeline outputs and exports are written.

- file_names_chr:

  Named character vector of input workbook filenames.

- sheet_names_chr:

  Named character vector of worksheet names to read from input
  workbooks.

- macro_cache_path_1L_chr:

  Scalar file path to the cached macroeconomic index `.rds` file.

- qa_overrides_tb:

  Optional tibble of manual QA flag overrides keyed by `Paper_id` or
  grain.

- exclude_interventions_chr:

  Character vector of intervention labels to exclude from downstream
  analysis.

- exclude_qa_pattern_1L_chr:

  Scalar regular expression matching `QA_Flags` entries to exclude.

- exclude_conv_statuses_chr:

  Character vector of `Reviewer_Conversion_Status` values to exclude
  from downstream analysis.

- t_low_aud_1L_dbl:

  Numeric scalar lower willingness-to-pay threshold in AUD (e.g., 28,000
  AUD/QALY).

- t_high_aud_1L_dbl:

  Numeric scalar upper willingness-to-pay threshold in AUD (e.g., 50,000
  AUD/QALY).

- wtp_aud_1L_dbl:

  Numeric scalar reference willingness-to-pay threshold in AUD used for
  net monetary benefit evaluation.

- prob_cut_1L_dbl:

  Numeric scalar probability threshold used to classify probabilistic
  cost-effectiveness.

- html_file_name_1L_chr:

  Scalar character filename for the rendered HTML comparison report.

- export_prefix_1L_chr:

  Scalar character filename prefix used when exporting visual-comparison
  tables.

- allow_ce_only_lgl:

  Logical scalar; if `TRUE` (default), retains rows

- exclude_neuromod_1L_lgl:

  Logical scalar; if `TRUE`, records that neuromodulation arms are
  excluded by
  [`make_cohort_ce_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_cohort_ce_results_ls.md).
  Defaults to `FALSE`.

- exclude_med_proc_1L_lgl:

  Logical scalar; if `TRUE`, records that pharmacotherapy and
  `"Medications and procedures (out of scope)"` rows are excluded by
  [`make_cohort_ce_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_cohort_ce_results_ls.md).
  Defaults to `FALSE`. with any cost-effectiveness value, status, or
  reviewer code even when incremental cost/outcome fields are missing.
  If `FALSE`, restricts to rows with a complete cost-outcome-CE trio or
  `Dominant`/`Dominated` status.

## Value

Named list of visual-comparison batch settings.
