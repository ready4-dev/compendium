# Build Shared Cohort Comparison Base Table

Aligns Pooled, Australian, and International cohort summary counts and
optional extended percentages across shared grouping keys.

## Usage

``` r
make_cohort_comparison_base_tb(
  aus_tb,
  intl_tb,
  pool_tb,
  key_cols_chr,
  include_extended_pct_1L_lgl = FALSE
)
```

## Arguments

- aus_tb:

  Tibble of Australian cohort summary counts grouped by `key_cols_chr`.

- intl_tb:

  Tibble of international cohort summary counts grouped by
  `key_cols_chr`.

- pool_tb:

  Tibble of pooled cohort summary counts grouped by `key_cols_chr`.

- key_cols_chr:

  Character vector of join key column names shared across cohort summary
  tables.

- include_extended_pct_1L_lgl:

  Logical scalar; whether to compute extended percentage breakdowns and
  conclusive-comparison counts.

## Value

Tibble containing joined cohort counts and percentages keyed by
`key_cols_chr`.
