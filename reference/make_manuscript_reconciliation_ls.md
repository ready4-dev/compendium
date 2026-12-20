# Make a row-level reconciliation bundle comparing the summary mirror against a pipeline tier

Joins per-study, per-summary-row evaluation counts and 4-bucket verdicts
between a manuscript mirror bundle and a selected tier of the validation
report table, reporting differences as pipeline count minus
summary-mirror count.

## Usage

``` r
make_manuscript_reconciliation_ls(
  ms_mirror_ls,
  report_ls,
  tier_1L_chr = c("comp", "interv", "priority", "all"),
  verdict_col_1L_chr = c("Reviewer Verdict", "Auto Verdict")
)
```

## Arguments

- ms_mirror_ls:

  Output list returned by
  [`make_manuscript_mirror_ls()`](https://ready4-dev.github.io/compendium/reference/make_manuscript_mirror_ls.md)
  containing `item_tb`.

- report_ls:

  Output list returned by
  [`make_cohort_report_ls()`](https://ready4-dev.github.io/compendium/reference/make_cohort_report_ls.md)
  containing `full_tb`.

- tier_1L_chr:

  Length-1 character pipeline tier to reconcile against the mirror; one
  of `"comp"` (default, 1 per Comparison), `"interv"` (1 per
  Intervention), `"priority"`, or `"all"`.

- verdict_col_1L_chr:

  Length-1 character verdict column in `full_tb` to bucket; either
  `"Reviewer Verdict"` (default) or `"Auto Verdict"`.

## Value

Named list with `row_cmp_tb` (full comparison tibble keyed by
`summary_row_idx` and `Study_ID`), `diff_tb` (subset with any non-zero
`Diff_*` column), `n_ms`, `n_tier`, and `n_diff_row`.
