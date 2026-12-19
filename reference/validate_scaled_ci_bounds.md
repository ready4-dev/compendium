# Validate Scaled Confidence Interval Bounds

Checks cost-effectiveness, incremental cost, and incremental outcome
confidence intervals for inverted bounds or point estimates falling
outside numeric bounds (reusing
[`validate_point_in_ci_lgl()`](https://ready4-dev.github.io/compendium/reference/validate_point_in_ci_lgl.md)).

## Usage

``` r
validate_scaled_ci_bounds(
  master_ci_tb,
  tol_abs_dbl = 1e-04,
  tol_rel_dbl = 0.01
)
```

## Arguments

- master_ci_tb:

  Tibble of Stage 4 harmonised records
  (`pipe_res$stage4_ls$master_ci_tb`).

- tol_abs_dbl:

  Numeric scalar; absolute tolerance passed to
  [`validate_point_in_ci_lgl()`](https://ready4-dev.github.io/compendium/reference/validate_point_in_ci_lgl.md)
  and inverted-bound checks. Default `1e-4`.

- tol_rel_dbl:

  Numeric scalar; relative tolerance passed to
  [`validate_point_in_ci_lgl()`](https://ready4-dev.github.io/compendium/reference/validate_point_in_ci_lgl.md)
  and inverted-bound checks. Default `0.01`.

## Value

A tibble of flagged rows across available domains (`"CE"`, `"Cost"`,
`"Outcome"`), with `Issue` indicating `"Point_Outside_CI"` and/or
`"Inverted_CI"`. Returns an empty tibble if no issues are found or
required columns are absent.
