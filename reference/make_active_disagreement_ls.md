# Make an active-disagreement summary comparing Review Team vs. Automated Rule verdicts

Compares review-team verdicts against automated rule verdicts for a
chosen evaluation tier while excluding expected information gaps where
the automated check deferred to `"Uncertain"` (or
`"ROI > 1 (judgement call)"`) because uncertainty figures were absent
from the extraction spreadsheet.

## Usage

``` r
make_active_disagreement_ls(
  report_ls,
  tier_1L_chr = c("interv", "comp", "primary", "priority", "all"),
  rev_col_1L_chr = "Reviewer Verdict",
  auto_col_1L_chr = "Auto Verdict"
)
```

## Arguments

- report_ls:

  Output list from
  [`make_cohort_report_ls()`](https://ready4-dev.github.io/compendium/reference/make_cohort_report_ls.md)
  containing `full_tb` and optionally `manuscript_ls`.

- tier_1L_chr:

  Length-1 character evaluation tier: `"interv"` (default), `"comp"` /
  `"primary"`, `"priority"`, or `"all"`.

- rev_col_1L_chr:

  Length-1 character column name for review-team verdicts.

- auto_col_1L_chr:

  Length-1 character column name for automated rule verdicts.

## Value

Named list with `summary_counts_tb`, `verdict_matrix_tb`,
`by_category_tb`, `definite_diff_tb`, `optional_diff_tb`,
`active_diff_tb`, and integer count scalars.
