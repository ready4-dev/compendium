# Extract Point-Estimate Substring Preceding Confidence Intervals

Extract Point-Estimate Substring Preceding Confidence Intervals

## Usage

``` r
transform_to_extract_point_estimate_text(
  .data,
  source_col,
  output_col = "Point_Estimate_Text"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- output_col:

  Output column name (default `"Point_Estimate_Text"`).

## Value

`.data` with `output_col` populated via
[`get_point_estimate()`](https://ready4-dev.github.io/compendium/reference/get_point_estimate.md).
