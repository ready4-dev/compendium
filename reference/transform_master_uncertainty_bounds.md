# Parse Cost-Effectiveness Uncertainty Bounds From `Final_Result_Text`

Populates missing `CE_CI_Lower`, `CE_CI_Upper`, `CE_CI_Lower_Status`,
and `CE_CI_Upper_Status` columns on `master_tb` by parsing
`Final_Result_Text` via
[`get_uncertainty_bounds_from_text()`](https://ready4-dev.github.io/compendium/reference/get_uncertainty_bounds_from_text.md).

## Usage

``` r
transform_master_uncertainty_bounds(master_tb)
```

## Arguments

- master_tb:

  Master evaluation tibble containing `Final_Result_Text`.

## Value

`master_tb` with populated `CE_CI_*` columns.
