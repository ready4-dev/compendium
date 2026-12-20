# Add optional snapshot triage annotations onto a reconciliation diff tibble

Add optional snapshot triage annotations onto a reconciliation diff
tibble

## Usage

``` r
add_manuscript_triage_tb(diff_tb, triage_tb = NULL)
```

## Arguments

- diff_tb:

  Reconciliation `diff_tb` tibble from
  [`make_manuscript_reconciliation_ls()`](https://ready4-dev.github.io/compendium/reference/make_manuscript_reconciliation_ls.md).

- triage_tb:

  Optional tibble requiring both `summary_row_idx` and `Study_ID`.

## Value

A tibble (`diff_tb`) with `Triage_Bucket` and `Owner` columns added (or
`NULL` if `diff_tb` is not a data frame).
