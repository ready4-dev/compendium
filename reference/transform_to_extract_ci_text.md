# Extract Lower and Upper Confidence Interval Text Spans

Extract Lower and Upper Confidence Interval Text Spans

## Usage

``` r
transform_to_extract_ci_text(
  .data,
  source_col,
  lower_col = "CI_Lower_Text",
  upper_col = "CI_Upper_Text"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing confidence interval text.

- lower_col:

  Output column name for lower bound text.

- upper_col:

  Output column name for upper bound text.

## Value

`.data` with `lower_col` and `upper_col` added.
