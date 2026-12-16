# Build High-Level Cost-Effectiveness Summary Table

Computes overall paper and comparison counts across conclusive and
uncertain cost-effectiveness outcomes.

## Usage

``` r
make_ce_summary_tb(classified_tb)
```

## Arguments

- classified_tb:

  Tibble of cost-effectiveness evaluations containing
  `CE_Classification` and metadata columns.

## Value

Tibble summarising aggregate cost-effectiveness counts and proportions.
