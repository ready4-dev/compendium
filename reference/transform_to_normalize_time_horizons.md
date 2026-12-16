# Standardize Time Horizon Labels on a Data Frame

Standardize Time Horizon Labels on a Data Frame

## Usage

``` r
transform_to_normalize_time_horizons(
  .data,
  source_col = "Time_Horizon",
  horizon_patterns_ls
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing time horizons (default
  `"Time_Horizon"`).

- horizon_patterns_ls:

  Named list of canonical time-horizon patterns.

## Value

`.data` with normalized `source_col` via
[`get_normalized_horizon()`](https://ready4-dev.github.io/compendium/reference/get_normalized_horizon.md).
