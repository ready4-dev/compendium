# Audit Prior Inflation and Currency Adjustments

Compares Summary and Extended numeric ratios against macro conversion
factors to detect pre-adjusted estimates.

## Usage

``` r
make_inflation_audit_ls(
  he_pipe_ls,
  ratio_tol_dbl = 0.03,
  infl_thresh_dbl = 0.015
)
```

## Arguments

- he_pipe_ls:

  Named list of upstream Stage 1-3 health-economic pipeline objects.

- ratio_tol_dbl:

  Numeric scalar relative tolerance around 1 used when testing whether
  ratios indicate prior adjustment.

- infl_thresh_dbl:

  Numeric scalar minimum relative ratio deviation from 1 required to
  classify an estimate as inflation-adjusted.

## Value

Named list containing paper-level and row-level inflation audit tables.
