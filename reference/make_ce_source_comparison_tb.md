# Compare Summary and Extended Cost-Effectiveness Results

Aligns Stage 1 Summary cost-effectiveness estimates with Extended sheet
values to detect concordance or discrepancies.

## Usage

``` r
make_ce_source_comparison_tb(master_tb, extended_ce_tb, rel_tol_dbl = 0.01)
```

## Arguments

- master_tb:

  Tibble of Stage 1 master cost-effectiveness evaluations.

- extended_ce_tb:

  Tibble of cost-effectiveness results extracted from the Extended
  sheet.

- rel_tol_dbl:

  Numeric scalar relative tolerance used when comparing Summary and
  Extended numeric values.

## Value

Tibble comparing Summary and Extended cost-effectiveness point estimates
and statuses.
