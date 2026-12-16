# Run Pooled Cost-Effectiveness Synthesis Pipeline

Combines Australian and international cohorts, generates divergence
tables, and optionally exports report workbooks.

## Usage

``` r
make_pooled_ce_analysis_ls(
  ingested_ls,
  cohort_ce_ls,
  export_outputs_1L_lgl = TRUE
)
```

## Arguments

- ingested_ls:

  Named list of ingested EAG workbook sheets and metadata.

- cohort_ce_ls:

  Named list of cohort-level cost-effectiveness result bundles produced
  by
  [`make_cohort_ce_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_cohort_ce_results_ls.md).

- export_outputs_1L_lgl:

  Logical scalar; whether to write pooled analysis tables and workbooks
  to disk.

## Value

Named list of pooled and cohort-stratified cost-effectiveness tables.
