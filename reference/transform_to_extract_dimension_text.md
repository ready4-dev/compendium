# Extract Outcome-Dimension-Specific Substrings From Multi-Dimension Text

Extract Outcome-Dimension-Specific Substrings From Multi-Dimension Text

## Usage

``` r
transform_to_extract_dimension_text(
  .data,
  source_col,
  result_dimension_patterns_ls,
  dimension_col = "Result_Dimension",
  detected_dimensions_col = "Detected_Result_Dimensions",
  dimension_separator_patterns_chr = c("\\s+and\\s+", "\\s*&\\s*",
    "\\s*;\\s*"),
  output_col = "Dimension_Specific_Text",
  result_status_patterns_ls = NULL
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing statistic text.

- result_dimension_patterns_ls:

  Named list of outcome dimension regex patterns.

- dimension_col:

  Unquoted column name containing target dimension code.

- detected_dimensions_col:

  Unquoted column name containing all detected dimensions on the row.

- dimension_separator_patterns_chr:

  Regex separators splitting multiple dimensions within one sentence.

- output_col:

  Output column name for dimension-specific text.

- result_status_patterns_ls:

  Optional named list of qualitative status patterns.

## Value

`.data` with `output_col` populated via
[`get_dimension_text()`](https://ready4-dev.github.io/compendium/reference/get_dimension_text.md).
