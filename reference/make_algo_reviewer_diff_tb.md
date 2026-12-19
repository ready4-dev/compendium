# Flag active algorithm vs. reviewer contradictions (Report 2)

Strictly skips escalated rows (CE_Needs_Escalation_lgl == TRUE) and NA
algorithmic classifications.

## Usage

``` r
make_algo_reviewer_diff_tb(
  cohort_ce_ls,
  cohort_1L_chr,
  aus_class_tb = NULL,
  algo_col_1L_chr = "CE_Classification",
  esc_col_1L_chr = "CE_Needs_Escalation_lgl"
)
```

## Arguments

- cohort_ce_ls:

  Output from make_cohort_ce_results_ls().

- cohort_1L_chr:

  "Australia" or "International".

- aus_class_tb:

  Required for Australia (ingested_ls\$aus_classifications_tb).

- algo_col_1L_chr:

  Column holding pre-reviewer algorithmic verdict.

- esc_col_1L_chr:

  Column for holding escalation verdict.

## Value

Tibble of genuine active-algorithm vs. reviewer contradictions.
