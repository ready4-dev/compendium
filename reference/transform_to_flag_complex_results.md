# Flag Rows Requiring Multi-Dimension, Horizon, or Subgroup Expansion

Flag Rows Requiring Multi-Dimension, Horizon, or Subgroup Expansion

## Usage

``` r
transform_to_flag_complex_results(
  .data,
  result_dimensions_col = "Detected_Result_Dimensions",
  dimension_text_col = "Dimension_Text",
  multi_dimension_patterns_chr = c("QALY; DALY", "QALY; PSP", "QALY; RELAPSE",
    "DALY; MDE_DAY"),
  horizon_patterns_ls = list(`3-month` = c("3-month", "3 month"), `6-month` = c("6mth",
    "6-month", "6 month"), `1-year` = c("1 year", "1-year", "1yr", "1 yr"), `31-year` =
    c("31 year", "31-year")),
  subgroup_patterns_ls = list(Distress = c("high distress", "low distress"))
)
```

## Arguments

- .data:

  Data frame or tibble.

- result_dimensions_col:

  Unquoted column name of detected dimensions.

- dimension_text_col:

  Unquoted column name of result text to scan.

- multi_dimension_patterns_chr:

  Character vector of multi-dimension combinations requiring expansion.

- horizon_patterns_ls:

  Named list of time-horizon patterns.

- subgroup_patterns_ls:

  Named list of subgroup patterns.

## Value

`.data` with boolean flags `Multi_Dimension_Result`,
`Has_Multiple_Horizons`, `Needs_Horizon_Expansion`, and
`Needs_Subgroup_Expansion`.
