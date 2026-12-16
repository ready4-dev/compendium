# Extract Numeric Point Estimate Value and Unit Scale From Result Text

Extract Numeric Point Estimate Value and Unit Scale From Result Text

## Usage

``` r
transform_to_extract_result_value(
  .data,
  source_col,
  status_col = "Result_Status",
  output_col = "Result_Value",
  scale_col = "Result_Value_Scale"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing point-estimate text.

- status_col:

  Retained for pipeline signature compatibility.

- output_col:

  Output column name for extracted numeric value.

- scale_col:

  Output column name for extracted unit scale (`"million"`, `"billion"`,
  or `""`).

## Value

`.data` with `output_col` and `scale_col` populated via
[`get_numeric_result()`](https://ready4-dev.github.io/compendium/reference/get_numeric_result.md).
