# Build Side-by-Side Cohort Comparison Table

Produces side-by-side Pooled, Australian, and International counts and
CE percentages sorted by pooled volume.

## Usage

``` r
make_side_by_side_pf_tb(aus_tb, intl_tb, pool_tb, key_cols_chr)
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

Tibble of side-by-side cohort counts and CE percentages.
