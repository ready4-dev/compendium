# Coalesce and Unit-Scale Final Point Estimates, Confidence Bounds, and Text

Combines expanded, categorical, and base extraction tiers into
`Final_Result_Status`, `Final_Result_Value`, `CI_Lower_Value_Adjusted`,
`CI_Upper_Value_Adjusted`, and `Final_Result_Text` using
[`make_scaled_numeric_values()`](https://ready4-dev.github.io/compendium/reference/make_scaled_numeric_values.md).

## Usage

``` r
transform_to_scaled_final_results(.data, scale_multipliers_dbl)
```

## Arguments

- .data:

  Data frame or tibble containing extracted status, value, scale, and CI
  columns.

- scale_multipliers_dbl:

  Named numeric vector mapping scale names (e.g., `"million"`,
  `"billion"`) to multipliers.

## Value

`.data` with coalesced and unit-scaled final result columns.
