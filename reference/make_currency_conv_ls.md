# Make currency-conversion, sheet-mismatch, and review-gate audit bundle

Make currency-conversion, sheet-mismatch, and review-gate audit bundle

## Usage

``` r
make_currency_conv_ls(
  cohort_ls,
  author_year_tb,
  target_curr_1L_chr = "AUD",
  target_yr_1L_chr = "2024",
  flag_projected_idx_1L_lgl = TRUE,
  flag_approx_ci_1L_lgl = TRUE,
  extra_med_idx_fn = NULL
)
```

## Arguments

- cohort_ls:

  Locked cohort results list containing `pipe_ls`.

- author_year_tb:

  One-row-per-study Author / Year lookup.

- target_curr_1L_chr:

  Target currency code (default `"AUD"`).

- target_yr_1L_chr:

  Target price year (default `"2024"`).

- flag_projected_idx_1L_lgl:

  Logical; flag `Projected_*` index statuses as Medium.

- flag_approx_ci_1L_lgl:

  Logical; flag `SOCIETAL_CI_APPROX_GENERAL_INDEX` harmonisation as
  Medium.

- extra_med_idx_fn:

  Optional predicate taking the paper-level tibble and returning logical
  flags.

## Value

Named list with `row_tb`, `idx_tb`, `row_issues_tb`, `idx_issues_tb`,
`gate_issues_tb`, `n_row_high`, `n_row_med`, `n_idx_high`, `n_idx_med`,
and `target_lbl_1L`.
