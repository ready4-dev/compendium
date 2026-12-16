# Check Whether a Point Estimate Lies Within Its Confidence Interval Bounds

Evaluates `lo <= pt <= hi` for numeric confidence interval bounds using
a relative rounding tolerance
(`max(tol_abs_dbl, tol_rel_dbl * abs(pt))`).

## Usage

``` r
validate_point_in_ci_lgl(
  pt_num,
  lo_num,
  hi_num,
  lo_st,
  hi_st,
  tol_abs_dbl = 1e-04,
  tol_rel_dbl = 0.01
)
```

## Arguments

- pt_num:

  Numeric vector of point estimates.

- lo_num:

  Numeric vector of lower confidence bounds.

- hi_num:

  Numeric vector of upper confidence bounds.

- lo_st:

  Character vector of lower bound statuses (`"Numeric"` when bounded).

- hi_st:

  Character vector of upper bound statuses (`"Numeric"` when bounded).

- tol_abs_dbl:

  Absolute rounding tolerance.

- tol_rel_dbl:

  Relative rounding tolerance.

## Value

Logical vector indicating whether each point estimate is bracketed.
