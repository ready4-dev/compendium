# Build Prevention First Summary Table at Specified Grouping Level

Aggregates paper and comparison counts and cost-effectiveness breakdowns
across `grp_cols_chr`.

## Usage

``` r
make_pf_summary_level_tb(data_tb, grp_cols_chr)
```

## Arguments

- data_tb:

  Tibble of cost-effectiveness comparisons to summarise or prepare.

- grp_cols_chr:

  Character vector of grouping column names for stratified summaries.

## Value

Tibble summarising counts and percentages for the requested grouping
level.
