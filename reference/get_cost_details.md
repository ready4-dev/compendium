# Parse Scaled Point Estimate, Sign, and Confidence Bounds From Cost Text

Parse Scaled Point Estimate, Sign, and Confidence Bounds From Cost Text

## Usage

``` r
get_cost_details(
  cost_text_chr,
  cost_direction_patterns_ls,
  scale_multipliers_dbl
)
```

## Arguments

- cost_text_chr:

  Scalar cost description string.

- cost_direction_patterns_ls:

  Named list of regex patterns used by
  [`get_cost_direction()`](https://ready4-dev.github.io/compendium/reference/get_cost_direction.md)
  to infer sign direction (`"Negative"` or `"Positive"`).

- scale_multipliers_dbl:

  Named numeric vector mapping scale names to multipliers.

## Value

One-row tibble with columns `Cost_Status`, `Cost_Value`, `Cost_Scale`,
`Cost_CI_Lower`, and `Cost_CI_Upper`.
