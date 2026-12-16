# Build Grouped Cost-Effectiveness Summary Table

Computes paper counts, comparison counts, and CE/Not-CE/Uncertain
breakdowns grouped by `grp_cols_chr`.

## Usage

``` r
make_grouped_ce_summary_tb(data_tb, grp_cols_chr)
```

## Arguments

- data_tb:

  Tibble of cost-effectiveness comparisons to summarise or prepare.

- grp_cols_chr:

  Character vector of grouping column names for stratified summaries.

## Value

Tibble of grouped cost-effectiveness summary counts.
