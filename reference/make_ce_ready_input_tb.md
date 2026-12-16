# Prepare Harmonised Data for Cost-Effectiveness Classification

Standardises numeric columns, outcome signs, and helper fields required
by the Section A-D classification rules.

## Usage

``` r
make_ce_ready_input_tb(data_tb)
```

## Arguments

- data_tb:

  Tibble of cost-effectiveness comparisons to summarise or prepare.

## Value

Tibble ready for sequential cost-effectiveness rule classification.
