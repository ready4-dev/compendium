# Detect Outcome Dimensions Across Multiple Text Columns

Detect Outcome Dimensions Across Multiple Text Columns

## Usage

``` r
transform_to_extract_result_dimensions(
  .data,
  source_cols,
  result_dimension_patterns_ls,
  output_col = "Detected_Result_Dimensions"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_cols:

  Character vector or tidy-selection of column names to scan.

- result_dimension_patterns_ls:

  Named list of outcome dimension patterns.

- output_col:

  Output column name (default `"Detected_Result_Dimensions"`).

## Value

`.data` with semicolon-delimited dimension codes in `output_col`.
