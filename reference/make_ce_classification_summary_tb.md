# Summarise Cost-Effectiveness Classifications

Aggregates comparison and paper counts by `CE_Classification`.

## Usage

``` r
make_ce_classification_summary_tb(classified_tb)
```

## Arguments

- classified_tb:

  Tibble of cost-effectiveness evaluations containing
  `CE_Classification` and metadata columns.

## Value

Tibble summarising counts and percentages per classification tier.
