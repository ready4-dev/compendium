# Build Australian vs. International Divergence Table

Compares Australian and international cost-effectiveness rates and
dominant evidence patterns across PF categories.

## Usage

``` r
make_hq_divergence_pf_tb(aus_tb, intl_tb, pool_tb, key_cols_chr)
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

## Value

Tibble detailing cohort percentages, percentage-point differences, and
dominant patterns.
